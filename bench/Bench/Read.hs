{-# LANGUAGE OverloadedStrings #-}

module Bench.Read (benchmarks) where

import Control.DeepSeq (NFData)
import Control.Monad
import Control.Monad.Base (liftBase)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Primitive (stToPrim)
import Control.Monad.ST (stToIO)
import Control.Monad.Trans.Control (liftBaseWith, restoreM)
import Data.Bits (shiftL)
import Data.ByteString qualified as B
import Data.Conduit (runConduitRes, (.|))
import Data.Conduit.List qualified as CL
import Data.Map.Strict qualified as M
import Data.STRef (newSTRef, readSTRef)
import Lynceus
import System.FilePath

import Bench.Utils
import Codec.Archive.Zip

-- | Reading archives: scanning them, every way of reading their entries,
-- and unpacking them. None of these commits anything.
benchmarks :: Group
benchmarks =
  group
    "read"
    [ scanning "getEntries" smallEntries 10 (M.size <$> getEntries),
      readingEntries Store,
      readingEntries Deflate,
      readingEntries BZip2,
      readingEntries Zstd,
      reading "sourceEntry" Deflate corpus $ \_ ->
        forM corpus $ \(s, _) ->
          sourceEntry s (CL.fold (\n b -> n + B.length b) (0 :: Int)),
      reading "getEntrySource" Deflate corpus $ \_ ->
        forM_ corpus $ \(s, _) -> do
          source <- getEntrySource s
          liftIO (runConduitRes (source .| CL.sinkNull)),
      reading "checkEntry" Deflate corpus $ \_ ->
        forM corpus (checkEntry . fst),
      reading "saveEntry" Deflate corpus $ \dir ->
        forM_ (zip [1 :: Int ..] corpus) $ \(i, (s, _)) ->
          saveEntry s (dir </> ("entry-" <> show i)),
      reading "unpackInto" Deflate corpus $ \dir ->
        unpackInto (dir </> "unpacked"),
      bench "unpackInto links" . withSetupWhnf withLinks $ \(dir, path) ->
        nfIO (withArchive path (unpackInto (dir </> "unpacked"))),
      scanning "tiny archive" tinyEntries 100 $ do
        xs <- getEntries
        contents <- forM (M.keys xs) $ \s -> do
          exists <- doesEntryExist s
          desc <- getEntryDesc s
          b <- getEntry s
          return (exists, show desc, b)
        comment <- getArchiveComment
        desc <- getArchiveDescription
        return (contents, comment, show desc),
      scanning "empty archive" [] 100 (M.size <$> getEntries),
      bench "entry comments" . withSetupWhnf withComments $
        \path -> repeatedIO 100 (withArchive path (show <$> getEntries)),
      bench "archive comment" . withSetupWhnf commented $
        \path -> repeatedIO 100 (withArchive path getArchiveComment),
      scanning "monad instances" tinyEntries 100 $ do
        xs <- liftBaseWith (\run -> run getEntries) >>= restoreM
        liftBase (return ())
        n <- stToPrim (newSTRef (M.size xs) >>= readSTRef)
        liftIO (stToIO (return n))
    ]
  where
    readingEntries m =
      reading ("getEntry " <> show m) m corpus $ \_ ->
        forM corpus (getEntry . fst)
    -- Entries that record symbolic links to files in their directories.
    withLinks = do
      dir <- fresh "read unpackInto links"
      path <-
        archiveWith
          (dir </> "archive.zip")
          Store
          (setExternalFileAttrs (shiftL 0o120777 16))
          [(s, "data.txt") | (s, _) <- corpus]
      return (dir, path)
    withComments = do
      dir <- fresh "read entry comments"
      archiveWith
        (dir </> "archive.zip")
        Store
        (setEntryComment "Ünïcödé")
        tinyEntries
    commented = do
      dir <- fresh "read archive comment"
      path <- archive (dir </> "archive.zip") Store tinyEntries
      -- The signature of the end of the central directory in the comment
      -- is found first when the archive is scanned from its end, and then
      -- rejected because of the comment length that follows it.
      withArchive path . setArchiveComment $
        "PK\x05\x06 is the signature of the end of the central directory."
      return path

-- | Measure actions on an archive of the given entries compressed with the
-- given method, which take a fresh directory for files they write.
reading ::
  NFData a =>
  String ->
  CompressionMethod ->
  Entries ->
  (FilePath -> ZipArchive a) ->
  Bench
reading name m xs actions =
  bench name . withSetupWhnf setup $ \(dir, path) ->
    nfIO (withArchive path (actions dir))
  where
    setup = do
      dir <- fresh ("read " <> name)
      path <- archive (dir </> "archive.zip") m xs
      return (dir, path)

-- | Measure opening an archive of the given entries the given number of
-- times and running the given actions each time.
scanning :: NFData a => String -> Entries -> Int -> ZipArchive a -> Bench
scanning name xs n actions =
  bench name . withSetupWhnf setup $ \path ->
    repeatedIO n (withArchive path actions)
  where
    setup = do
      dir <- fresh ("read " <> name)
      archive (dir </> "archive.zip") Store xs
