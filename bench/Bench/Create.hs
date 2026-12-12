{-# LANGUAGE OverloadedStrings #-}

module Bench.Create (benchmarks) where

import Control.Monad
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Conduit.List qualified as CL
import Lynceus
import System.Directory (createFileLink)
import System.FilePath

import Bench.Utils
import Codec.Archive.Zip

-- | Creating archives from entries of every kind of source, compressed with
-- every method.
benchmarks :: Group
benchmarks =
  group
    "create"
    [ adding Store corpus,
      adding Deflate corpus,
      adding BZip2 corpus,
      adding Zstd corpus,
      creating "addEntry incompressible" none $ \_ ->
        addAll Deflate incompressibleEntries,
      creating "addEntry small entries" none $ \_ ->
        addAll Store smallEntries,
      creating "sinkEntry" none $ \_ ->
        forM_ corpus $ \(s, b) -> do
          sinkEntry Deflate (CL.sourceList (chunksOf 256 b)) s
          setModTime epoch s,
      creating "loadEntry" (`corpusFiles` corpus) $ \root ->
        forM_ corpus $ \(s, _) ->
          loadEntry Deflate s (root </> unEntrySelector s),
      creating "packDirRecur" filesWithLink $
        packDirRecur Deflate mkEntrySelector,
      creating "packDirRecur'" filesWithLink $
        packDirRecur' Deflate mkEntrySelector (setEntryComment "Packed."),
      creating "copyEntry" sourceArchive $ \source ->
        forM_ corpus $ \(s, _) -> copyEntry source s s
    ]
  where
    adding m xs = creating ("addEntry " <> show m) none $ \_ -> addAll m xs
    addAll m = mapM_ $ \(s, b) -> do
      addEntry m b s
      setModTime epoch s
    none = const (return ())
    sourceArchive dir = archive (dir </> "source.zip") Deflate corpus
    -- A broken link, which is neither a file nor a directory, is skipped.
    filesWithLink dir = do
      root <- corpusFiles dir corpus
      createFileLink (root </> "nowhere") (root </> "broken-link")
      return root

-- | Measure creating an archive in a fresh directory, which the given
-- action prepares, with the archive actions that take what it returns.
creating ::
  String ->
  (FilePath -> IO a) ->
  (a -> ZipArchive ()) ->
  Bench
creating name prepare actions =
  bench name . withSetupWhnf setup $ \(dir, x) ->
    nfIO (createArchive (dir </> "archive.zip") (actions x))
  where
    setup = do
      dir <- fresh ("create " <> name)
      x <- prepare dir
      return (dir, x)

-- | Split a 'ByteString' into chunks of the given length.
chunksOf :: Int -> ByteString -> [ByteString]
chunksOf n b
  | B.null b = []
  | otherwise = B.take n b : chunksOf n (B.drop n b)
