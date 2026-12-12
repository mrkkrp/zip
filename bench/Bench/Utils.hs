{-# LANGUAGE OverloadedStrings #-}

-- | Helpers shared by the benchmarks.
module Bench.Utils
  ( -- * Files
    fresh,
    corpusFiles,

    -- * Contents
    Entries,
    corpus,
    smallEntries,
    tinyEntries,
    incompressibleEntries,
    compressible,
    epoch,
    renamed,

    -- * Archives
    archive,
    archiveWith,
    patchHeaders,
    patchAt,

    -- * Work
    repeatedIO,
  )
where

import Control.DeepSeq (NFData)
import Control.Monad
import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Char (isSpace)
import Data.Maybe (fromMaybe)
import Data.Time
import Data.Word (Word8)
import Lynceus
import System.Directory
import System.FilePath

import Codec.Archive.Zip

-- | Names and contents of entries.
type Entries = [(EntrySelector, ByteString)]

-- | An empty directory for the given benchmark, removed first if it
-- exists. All of them are under a directory that is the same on every
-- machine, because the library makes paths absolute and what it allocates
-- depends on their length.
fresh :: String -> IO FilePath
fresh name = do
  let dir = "/tmp/zip-lynceus" </> fmap dash name
  removePathForcibly dir
  createDirectoryIfMissing True dir
  return dir
  where
    dash c = if isSpace c then '-' else c

-- | Write the entries as files modified at 'epoch' under the given
-- directory and return the directory.
corpusFiles :: FilePath -> Entries -> IO FilePath
corpusFiles dir xs = do
  let root = dir </> "files"
  forM_ xs $ \(s, b) -> do
    let path = root </> unEntrySelector s
    createDirectoryIfMissing True (takeDirectory path)
    B.writeFile path b
    setModificationTime path epoch
  return root

-- | 1024 entries of 1 KiB of text in 16 directories.
corpus :: Entries
corpus = entries 1024 (compressible 1024)

-- | 1024 entries of 64 bytes.
smallEntries :: Entries
smallEntries = entries 1024 (compressible 64)

-- | 2 entries of 16 bytes, which need no Zip64 extensions even with the
-- low limits of development builds.
tinyEntries :: Entries
tinyEntries = entries 2 (compressible 16)

-- | 256 entries of 4 KiB of bytes that do not compress.
incompressibleEntries :: Entries
incompressibleEntries = entries 256 (bytes 256 4096)

-- | Entries of the given number in 16 directories, with contents by the
-- index of the entry.
entries :: Int -> (Int -> ByteString) -> Entries
entries n contents =
  [ (s, contents i)
  | i <- [1 .. n],
    Just s <- [mkEntrySelector ("dir-" <> show (i `mod` 16) </> name i)]
  ]
  where
    name i = "file-" <> show i <> ".txt"

-- | Text of the given length that compresses moderately, by its seed.
compressible :: Int -> Int -> ByteString
compressible = bytes 16

-- | Bytes of the given length drawn from the given number of distinct
-- values by a linear congruential generator with the given seed.
bytes :: Int -> Int -> Int -> ByteString
bytes alphabet n seed = fst (B.unfoldrN n step seed)
  where
    step s =
      let s' = s * 1103515245 + 12345
          x = 32 + (s' `shiftR` 16) `mod` alphabet
       in Just (fromIntegral x :: Word8, s')

-- | The given selector under the directory @renamed@.
renamed :: EntrySelector -> EntrySelector
renamed s = fromMaybe s (mkEntrySelector ("renamed" </> unEntrySelector s))

-- | The modification time of the entries that the benchmarks make. It is
-- always given, because what encoding a time allocates depends on it, and
-- by default the library takes the current time.
epoch :: UTCTime
epoch = UTCTime (fromGregorian 2020 1 1) 0

-- | Create an archive of the entries compressed with the given method.
archive :: FilePath -> CompressionMethod -> Entries -> IO FilePath
archive path m = archiveWith path m (const (return ()))

-- | Like 'archive', but run an action on each entry as well.
archiveWith ::
  FilePath ->
  CompressionMethod ->
  (EntrySelector -> ZipArchive ()) ->
  Entries ->
  IO FilePath
archiveWith path m patch xs = do
  createArchive path . forM_ xs $ \(s, b) -> do
    addEntry m b s
    setModTime epoch s
    patch s
  return path

-- | Apply a function to the bytes at the given offsets from the start of
-- every central directory file header.
patchHeaders :: [(Int, Word8 -> Word8)] -> ByteString -> ByteString
patchHeaders = patchAt "PK\x01\x02"

-- | Apply a function to the bytes at the given offsets from the start of
-- every occurrence of the given signature.
patchAt :: ByteString -> [(Int, Word8 -> Word8)] -> ByteString -> ByteString
patchAt sig fs = go
  where
    go b =
      let (before, rest) = B.breakSubstring sig b
       in if B.null rest
            then before
            else
              let header = foldl apply (B.take 64 rest) fs
               in before
                    <> B.take (B.length sig) header
                    <> go (B.drop (B.length sig) header <> B.drop 64 rest)
    apply h (i, f) =
      case B.indexMaybe h i of
        Nothing -> h
        Just x -> B.take i h <> B.singleton (f x) <> B.drop (i + 1) h

-- | Run an action the given number of times and evaluate its results.
repeatedIO :: NFData a => Int -> IO a -> Work
repeatedIO n = nfIO . replicateM n
