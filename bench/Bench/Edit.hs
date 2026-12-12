{-# LANGUAGE OverloadedStrings #-}

module Bench.Edit (benchmarks) where

import Control.Monad
import Data.ByteString qualified as B
import Data.Time
import Lynceus
import System.FilePath

import Bench.Utils
import Codec.Archive.Zip
import Codec.Archive.Zip.Unix qualified as Unix

-- | Every editing action on an existing archive, each committed once over
-- the 1024 entries of the archive, which the commit copies.
benchmarks :: Group
benchmarks =
  group
    "edit"
    [ editing "renameEntry" (corpusArchive Deflate none) $ \_ ->
        forEntry $ \s -> renameEntry s (renamed s),
      editing "deleteEntry" (corpusArchive Deflate none) $ \_ ->
        forM_ (everyOther corpus) $ \(s, _) -> deleteEntry s,
      recompressing Deflate Store,
      recompressing Deflate Zstd,
      recompressing Store Deflate,
      editing "setEntryComment" (corpusArchive Deflate none) $ \_ ->
        forEntry (setEntryComment "Ünïcödé comment on the entry"),
      editing
        "deleteEntryComment"
        (corpusArchive Deflate (setEntryComment "A comment on the entry"))
        (\_ -> forEntry deleteEntryComment),
      editing "setModTime" (corpusArchive Deflate none) $ \_ ->
        forM_ (zip (cycle times) corpus) $ \(t, (s, _)) -> setModTime t s,
      editing "addExtraField" (corpusArchive Deflate none) $ \_ ->
        forEntry $ \s -> do
          addExtraField 0xcafe (B.replicate 16 0) s
          addExtraField 0xbeef (B.replicate 8 1) s
          deleteExtraField 0xbeef s,
      editing
        "deleteExtraField"
        (corpusArchive Deflate (addExtraField 0xcafe (B.replicate 16 0)))
        (\_ -> forEntry (deleteExtraField 0xcafe)),
      editing "setExternalFileAttrs" (corpusArchive Deflate none) $ \_ ->
        forEntry (setExternalFileAttrs (Unix.fromFileMode 0o644)),
      editing "forEntries" (corpusArchive Deflate none) $ \_ ->
        forEntries (setExternalFileAttrs (Unix.fromFileMode 0o755)),
      editing "setArchiveComment" (corpusArchive Deflate none) $ \_ ->
        setArchiveComment "Ünïcödé comment on the whole archive",
      editing "deleteArchiveComment" commentedArchive $ \_ ->
        deleteArchiveComment,
      editing "addEntry" (corpusArchive Deflate none) $ \_ ->
        forM_ smallEntries $ \(s, b) -> adding b (renamed s),
      editing "rename added entries" (corpusArchive Deflate none) $ \_ -> do
        forM_ smallEntries $ \(s, b) -> adding b (renamed s)
        forM_ smallEntries $ \(s, _) ->
          renameEntry (renamed s) (renamed (renamed s))
        missing <- mkEntrySelector "missing.txt"
        renameEntry missing (renamed missing),
      editing "copyEntry" withSource $ \dir ->
        forM_ corpus $ \(s, _) ->
          copyEntry (dir </> "source.zip") s (renamed s),
      editing "commit twice" (corpusArchive Deflate none) $ \_ -> do
        forEntry $ \s -> renameEntry s (renamed s)
        commit
        forM_ (everyOther corpus) $ \(s, _) -> deleteEntry (renamed s),
      editing "undoEntryChanges" (corpusArchive Deflate none) $ \_ -> do
        forEntry (setEntryComment "A comment to undo")
        setArchiveComment "A comment to undo"
        forM_ (everyOther corpus) $ \(s, _) -> undoEntryChanges s
        undoArchiveChanges,
      editing "undoAll" (corpusArchive Deflate none) $ \_ -> do
        forEntry (setEntryComment "A comment to undo")
        forEntry (recompress Store)
        setArchiveComment "A comment to undo"
        undoAll
    ]
  where
    none = const (return ())
    recompressing from to =
      editing
        ("recompress " <> show from <> " to " <> show to)
        (corpusArchive from none)
        (\_ -> forEntry (recompress to))
    adding b s = addEntry Deflate b s >> setModTime epoch s
    forEntry f = forM_ corpus (f . fst)
    everyOther (x : _ : xs) = x : everyOther xs
    everyOther xs = xs
    times =
      [ UTCTime (fromGregorian 1970 1 1) 0,
        UTCTime (fromGregorian 2024 6 15) 43210,
        UTCTime (fromGregorian 2200 1 1) 0
      ]
    commentedArchive dir = do
      path <- corpusArchive Deflate none dir
      withArchive path (setArchiveComment "A comment on the whole archive")
      return path
    withSource dir = do
      _ <- archive (dir </> "source.zip") Deflate corpus
      corpusArchive Deflate none dir

-- | Create an archive of the corpus compressed with the given method in
-- the given directory, running the given action on each entry.
corpusArchive ::
  CompressionMethod ->
  (EntrySelector -> ZipArchive ()) ->
  FilePath ->
  IO FilePath
corpusArchive m f dir = archiveWith (dir </> "archive.zip") m f corpus

-- | Measure editing the archive that the given action prepares in a fresh
-- directory, with actions that take the directory.
editing ::
  String ->
  (FilePath -> IO FilePath) ->
  (FilePath -> ZipArchive a) ->
  Bench
editing name prepare actions =
  bench name . withSetupWhnf setup $ \(dir, path) ->
    nfIO (void (withArchive path (actions dir)))
  where
    setup = do
      dir <- fresh ("edit " <> name)
      path <- prepare dir
      return (dir, path)
