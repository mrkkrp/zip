{-# LANGUAGE OverloadedStrings #-}

module Bench.Pure
  ( selector,
    cp437,
    unix,
  )
where

import Control.Exception (SomeException, displayException)
import Data.ByteString qualified as B
import Data.List (sort)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Lynceus

import Codec.Archive.Zip
import Codec.Archive.Zip.CP437 (decodeCP437)
import Codec.Archive.Zip.Unix qualified as Unix

-- | Entry selectors and the exceptions of the library.
selector :: Group
selector =
  group
    "selector"
    [ bench "mkEntrySelector" (nf (fmap names) validPaths),
      bench "mkEntrySelector invalid" (nf (fmap names) invalidPaths),
      bench "unEntrySelector" (nf (fmap unEntrySelector) selectors),
      bench "getEntryName" (nf (fmap getEntryName) selectors),
      bench "Eq" (nf (zipWith (==) selectors) (reverse selectors)),
      bench "Ord" (nf (fmap getEntryName . sort) selectors),
      bench "Show" (nf (fmap show) selectors),
      bench
        "Show EntrySelectorException"
        (nf (fmap displayException) selectorExceptions),
      bench "Show ZipException" (nf (fmap show) zipExceptions)
    ]
  where
    names :: FilePath -> Maybe Text
    names path = getEntryName <$> mkEntrySelector path
    selectors = mapMaybe mkEntrySelector validPaths
    selectorExceptions = [e | Left e <- fmap selectorOr invalidPaths]
    selectorOr :: FilePath -> Either SomeException EntrySelector
    selectorOr = mkEntrySelector
    zipExceptions =
      concat . replicate 100 $
        [ EntryDoesNotExist "/tmp/archive.zip" (SomeEntrySelector s)
        | Just s <- [mkEntrySelector "dir/file.txt"]
        ]
          <> [ UnsupportedCompressionMethod BZip2,
               ParsingFailed "/tmp/archive.zip" "Expected signature"
             ]

-- | Paths that make valid selectors, by the hundred.
validPaths :: [FilePath]
validPaths =
  concat . replicate 100 $
    [ "file.txt",
      "dir/file.txt",
      "a/b/c/d/e/f/g/file.txt",
      "Dir/Mixed/CASE.TXT",
      "dir//double/slash.txt",
      "ünïcödé/naïve café.txt",
      "日本語/ファイル.txt"
    ]

-- | Paths that make no valid selectors, by the hundred, and one that is
-- too long.
invalidPaths :: [FilePath]
invalidPaths =
  replicate 70000 'a'
    : concat
      ( replicate
          100
          [ "",
            "/absolute/file.txt",
            "dir/",
            "../parent.txt",
            "dir/./file.txt",
            "dir/../file.txt",
            "invalid:colon.txt"
          ]
      )

-- | Decoding names in the CP437 encoding.
cp437 :: Group
cp437 =
  group
    "cp437"
    [ bench
        "decodeCP437"
        (nf decodeCP437 (B.concat (replicate 100 (B.pack [0 .. 255]))))
    ]

-- | Conversions between Unix file modes and external file attributes.
unix :: Group
unix =
  group
    "unix"
    [ bench "toFileMode" (nf (fmap (fromEnum . Unix.toFileMode)) attrs),
      bench "fromFileMode" (nf (fmap Unix.fromFileMode) modes)
    ]
  where
    attrs = [0, 0x10000 .. 0xffffffff]
    modes = [0 .. 0o7777]
