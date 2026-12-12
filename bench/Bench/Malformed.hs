{-# LANGUAGE OverloadedStrings #-}

module Bench.Malformed (benchmarks) where

import Control.Exception (SomeException, displayException, try)
import Control.Monad
import Data.Bits ((.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Map.Strict qualified as M
import Data.Word (Word8)
import Lynceus
import System.FilePath

import Bench.Utils
import Codec.Archive.Zip

-- | Archives that the library rejects or whose entries it skips, which the
-- setup makes by patching archives that it creates, and operations that
-- fail. Every failure is displayed.
benchmarks :: Group
benchmarks =
  group
    "malformed"
    [ scanning "not an archive" 1 (\_ -> return (compressible 16384 5)),
      scanning "too short" 100 (\_ -> return "PK\x05\x06"),
      scanning "encrypted" 100 (patched tinyEntries [(8, (.|. 1))]),
      scanning "newer version" 100 (patched tinyEntries [(6, const 64)]),
      scanning "unknown method" 100 (patched tinyEntries [(10, const 99)]),
      scanning "invalid names" 100 (patched tinyEntries [(46, const 47)]),
      scanning "CP437 names" 100 (patched unicode [(9, (.&. 0xf7))]),
      scanning "invalid UTF-8" 100 (patched unicode [(46, const 0xff)]),
      scanning "multi-disk" 100 $ \path ->
        patchAt "PK\x05\x06" [(4, const 1)]
          <$> (archive path Store tinyEntries >>= B.readFile),
      failing "corrupted local header" 100 corruptedLocalHeader $ \_ -> do
        xs <- getEntries
        forM (M.keys xs) getEntry,
      failing "missing entry" 100 tinyArchive $ \_ ->
        mkEntrySelector "missing.txt" >>= getEntry,
      failing "failed commit" 1 withSource $ \dir -> do
        forM_ corpus $ \(s, _) ->
          copyEntry (dir </> "source.zip") s (renamed s)
        -- Copied last, after the entries above, because its name sorts
        -- after theirs.
        missing <- mkEntrySelector "zzz/missing.txt"
        copyEntry (dir </> "source.zip") missing missing
        commit
    ]
  where
    unicode =
      [ (s, b)
      | (i, (_, b)) <- zip [1 :: Int ..] tinyEntries,
        Just s <- [mkEntrySelector ("ünïcödé-" <> show i <> ".txt")]
      ]
    tinyArchive dir = archive (dir </> "archive.zip") Store tinyEntries
    corruptedLocalHeader dir = do
      path <- tinyArchive dir
      b <- B.readFile path
      B.writeFile path (patchAt "PK\x03\x04" [(0, const 0)] b)
      return path
    withSource dir = do
      _ <- archive (dir </> "source.zip") Deflate corpus
      tinyArchive dir

-- | Patch the central directory file headers of an archive of the given
-- entries created at the given path.
patched ::
  Entries ->
  [(Int, Word8 -> Word8)] ->
  FilePath ->
  IO ByteString
patched xs fs path = do
  _ <- archive path Store xs
  patchHeaders fs <$> B.readFile path

-- | Measure trying to scan the given number of times the file whose
-- contents the given action makes, given a path to create files at.
scanning :: String -> Int -> (FilePath -> IO ByteString) -> Bench
scanning name n contents = failing name n prepare size
  where
    size _ = M.size <$> getEntries
    prepare dir = do
      b <- contents (dir </> "original.zip")
      let path = dir </> "archive.zip"
      B.writeFile path b
      return path

-- | Measure trying the given number of times the given actions, which take
-- the directory, on the archive that the given action prepares in a fresh
-- directory, displaying the exception if they fail.
failing ::
  Show a =>
  String ->
  Int ->
  (FilePath -> IO FilePath) ->
  (FilePath -> ZipArchive a) ->
  Bench
failing name n prepare actions =
  bench name . withSetupWhnf setup $ \(dir, path) ->
    repeatedIO n (outcome <$> try (withArchive path (actions dir)))
  where
    setup = do
      dir <- fresh ("malformed " <> name)
      path <- prepare dir
      return (dir, path)
    outcome = either display show
    display :: SomeException -> String
    display = displayException
