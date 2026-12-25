{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Main (main) where

import Control.Monad
import Control.Monad.Base (liftBase)
import Control.Monad.IO.Class
import Control.Monad.Trans.Control (liftBaseWith, restoreM)
import Data.Bits
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Builder qualified as LB
import Data.ByteString.Lazy qualified as LB
import Data.Conduit qualified as C
import Data.Conduit.List qualified as CL
import Data.DList qualified as DList
import Data.List (intercalate, isInfixOf, isSuffixOf)
import Data.Map (Map, (!))
import Data.Map.Strict qualified as M
import Data.Maybe (fromJust)
import Data.Ord (comparing)
import Data.Primitive.MutVar
import Data.Set qualified as E
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Time
import Data.Version
import Data.Word
import Numeric.Natural
import System.Directory
import System.FilePath ((</>))
import System.FilePath qualified as FP
import System.IO
import System.IO.Error (isDoesNotExistError)
import System.IO.Temp
import Test.Hspec
import Test.QuickCheck hiding ((.&.))
#ifndef mingw32_HOST_OS
import System.Posix qualified as Unix
#endif

import Codec.Archive.Zip
import Codec.Archive.Zip.CP437
import Codec.Archive.Zip.Internal (MsDosTime (..), toMsDosTime)
import Codec.Archive.Zip.Unix

ffffffff :: Natural
#ifdef HASKELL_ZIP_DEV_MODE
ffffffff = 250
#else
ffffffff = 0xffffffff
#endif

-- | Zip tests. Please note that the Zip64 feature is not currently tested
-- automatically because we'd need > 4GB of data. Handling such quantities
-- of data locally is problematic and even more problematic on CI.
main :: IO ()
main = hspec $ do
  describe "mkEntrySelectorPfm" mkEntrySelectorPfmSpec
  describe "unEntrySelector" unEntrySelectorSpec
  describe "getEntryName" getEntryNameSpec
  describe "EntrySelectorPfm" entrySelectorPfmSpec
  describe "exceptions" exceptionsSpec
  describe "decodeCP437" decodeCP437Spec
  describe "fromFileMode" fromFileModeSpec
  describe "toMsDosTime" toMsDosTimeSpec
  around withSandbox $ do
    describe "createArchive" createArchiveSpec
    describe "ZipArchive" zipArchiveSpec
    describe "withArchive" withArchiveSpec
    describe "archive comment" archiveCommentSpec
    describe "getEntryDesc" getEntryDescSpec
    describe "version needed" versionNeededSpec
    describe "addEntry" addEntrySpec
    describe "sinkEntry" sinkEntrySpec
    describe "loadEntry" loadEntrySpec
    describe "copyEntry" copyEntrySpec
    describe "checkEntry" checkEntrySpec
    describe "recompress" recompressSpec
    describe "entry comment" entryCommentSpec
    describe "setModTime" setModTimeSpec
    describe "extra field" extraFieldSpec
    describe "setExternalFileAttrsSpec" setExternalFileAttrsSpec
    describe "renameEntry" renameEntrySpec
    describe "deleteEntry" deleteEntrySpec
    describe "forEntries" forEntriesSpec
    describe "undoEntryChanges" undoEntryChangesSpec
    describe "undoArchiveChanges" undoArchiveChangesSpec
    describe "undoAll" undoAllSpec
    describe "consistency" consistencySpec
    describe "packDirRecur" packDirRecurSpec
    describe "prepended data" prependedDataSpec
    describe "packDirRecur'" packDirRecur'Spec
    describe "unpackInto" unpackIntoSpec

----------------------------------------------------------------------------
-- Arbitrary instances and generators

instance Arbitrary Text where
  arbitrary = T.pack <$> listOf1 arbitrary

instance Arbitrary ByteString where
  arbitrary = B.pack <$> scale (* 10) (listOf arbitrary)

instance Arbitrary CompressionMethod where
  arbitrary =
    elements
      [ Store,
#ifdef ENABLE_BZIP2
        BZip2,
#endif
#ifdef ENABLE_ZSTD
        Zstd,
#endif
        Deflate
      ]

instance Arbitrary UTCTime where
  arbitrary =
    UTCTime
      <$> (ModifiedJulianDay <$> choose (44239, 90989))
      <*> (secondsToDiffTime <$> choose (0, 86399))

-- | Generate a time of day in picoseconds, often a whole number of seconds
-- and sometimes a leap second.
timeOfDayGen :: Gen DiffTime
timeOfDayGen =
  picosecondsToDiffTime
    <$> oneof
      [ choose (0, 86400 * second - 1),
        (* second) <$> choose (0, 86399),
        choose (86400 * second, 86401 * second - 1)
      ]
  where
    second = 1000000000000

-- | Generate a 'UTCTime' that is representable by a 32-bit @time_t@.
timeT32Gen :: Gen UTCTime
timeT32Gen =
  UTCTime
    <$> (ModifiedJulianDay <$> choose (44239, 65441))
    <*> (secondsToDiffTime <$> choose (0, 86399))

newtype RelPath = RelPath FilePath

instance Show RelPath where
  show (RelPath path) = show path

instance Arbitrary RelPath where
  arbitrary = do
    p <-
      resize 10 $
        intercalate "/"
          <$> listOf1
            ( ((++) <$> vectorOf 3 charGen <*> listOf1 charGen)
                `suchThat` keptByWindows
            )
    case mkEntrySelector p of
      Nothing -> arbitrary
      Just _ -> return (RelPath p)
    where
      -- Windows drops dots and spaces at the end of names in some calls
      -- but not in others.
      keptByWindows x = not (any (`isSuffixOf` x) [".", " "])

instance Arbitrary EntrySelector where
  arbitrary = do
    RelPath x <- arbitrary
    case mkEntrySelector x of
      Nothing -> arbitrary
      Just s -> return s

data EM = EM EntrySelector EntryDescription (ZipArchive ()) deriving (Show)

instance Arbitrary EM where
  arbitrary = do
    s <- arbitrary
    method <- arbitrary
    content <- arbitrary
    modTime <- arbitrary
    comment <- arbitrary
    externalFileAttrs <- arbitrary
    extraFieldTag <- arbitrary `suchThat` (/= 1)
    extraFieldContent <- arbitrary `suchThat` ((< 0xffff) . B.length)
    let action = do
          addEntry method content s
          setModTime modTime s
          setEntryComment comment s
          addExtraField extraFieldTag extraFieldContent s
          setExternalFileAttrs externalFileAttrs s
    return $
      EM
        s
        EntryDescription
          { edVersionMadeBy = undefined,
            edVersionNeeded = undefined,
            edCompression = method,
            edModTime = modTime,
            edCRC32 = undefined,
            edCompressedSize = undefined,
            edUncompressedSize = fromIntegral (B.length content),
            edOffset = undefined,
            edComment = Just comment,
            edExtraField = M.singleton extraFieldTag extraFieldContent,
            edExternalFileAttrs = externalFileAttrs
          }
        action

data EC = EC (Map EntrySelector EntryDescription) (ZipArchive ())
  deriving (Show)

instance Arbitrary EC where
  arbitrary = do
    let f (EM s d z) = (s, (d, z))
    m <- M.fromList . fmap f <$> downScale (listOf arbitrary)
    return (EC (M.map fst m) (sequence_ $ snd <$> M.elems m))

charGen :: Gen Char
charGen =
  frequency
    [ (3, choose ('a', 'z')),
      (3, choose ('A', 'Z')),
      (3, choose ('0', '9')),
      (1, arbitrary `suchThat` (>= ' '))
    ]

binASCII :: Gen ByteString
binASCII = LB.toStrict . LB.toLazyByteString <$> go
  where
    go =
      frequency
        [ (10, (<>) <$> (LB.word8 <$> choose (0, 127)) <*> go),
          (1, return mempty)
        ]

instance Show (ZipArchive a) where
  show = const "<zip archive>"

----------------------------------------------------------------------------
-- Pure operations and periphery

mkEntrySelectorPfmSpec :: Spec
mkEntrySelectorPfmSpec = do
  describe "Portable" $ do
    let rejects x =
          mkEntrySelector x `shouldThrow` isEntrySelectorException x
        accepts x = do
          s <- mkEntrySelector x
          getEntryName s `shouldBe` T.pack x
    context "when absolute paths are passed" $
      it "they are rejected" $
        property $ \(RelPath x) ->
          rejects ('/' : x)
    context "when paths with a drive or a backslash at the start are passed" $
      it "they are rejected" $ do
        rejects "c:foo"
        rejects "c:/foo"
        rejects "c:\\foo"
        rejects "\\foo"
        rejects "\\\\server\\share\\foo"
#ifdef mingw32_HOST_OS
    context "when paths with a backslash in the middle are passed" $
      it "takes backslashes for path separators" $ do
        s <- mkEntrySelector "foo\\bar"
        getEntryName s `shouldBe` "foo/bar"
#else
    context "when paths with a backslash in the middle are passed" $
      it "they are rejected" $ do
        rejects "foo\\bar"
        rejects "foo/bar\\baz"
#endif
    context "when paths with trailing path separator are passed" $
      it "they are rejected" $ do
        rejects "foo/"
        rejects "foo/bar/"
    context "when paths with dot as path segment are passed" $
      it "they are rejected" $ do
        rejects "./foo/bar"
        rejects "foo/./bar"
        rejects "foo/bar/."
    context "when paths with double dot as path segment are passed" $
      it "they are rejected" $ do
        rejects "../foo/bar"
        rejects "foo/../bar"
        rejects "foo/bar/.."
    context "when too long paths are passed" $
      it "rejects them" $ do
        let path = replicate 0x10000 'a'
        mkEntrySelector path `shouldThrow` isEntrySelectorException path
    context "when paths have no segments" $
      it "they are rejected" $ do
        rejects "/"
        rejects "//"
    context "when correct paths are passed" $
      it "adequately represents them" $ do
        accepts "foo"
        accepts "one/two/three"
        accepts "something.txt"

  describe "PosixOnly" $ do
    let rejects x =
          mkEntrySelectorPfm @PosixOnly x
            `shouldThrow` isEntrySelectorException x
        accepts x = do
          s <- mkEntrySelectorPfm @PosixOnly x
          getEntryName s `shouldBe` T.pack x

    it "rejects paths containing backslashes" $ do
      rejects "a\\b\\c"
      rejects "one/two\\three"
    it "allows characters forbidden in Windows paths" $ do
      accepts "foo?"
      accepts "foo*"
      accepts "foo:"

  describe "WindowsOnly" $ do
    let rejects x =
          mkEntrySelectorPfm @WindowsOnly x
            `shouldThrow` isEntrySelectorException x
        accepts x y = do
          s <- mkEntrySelectorPfm @WindowsOnly x
          getEntryName s `shouldBe` T.pack y

    it "treats backslashes as separators" $ do
      accepts "a\\b\\c" "a/b/c"
      accepts "one/two\\three" "one/two/three"
    it "rejects characters forbidden in Windows paths" $ do
      rejects "foo?"
      rejects "foo*"
      rejects "foo:"

unEntrySelectorSpec :: Spec
unEntrySelectorSpec =
  context "when entry selector exists" $
    it "has corresponding path" . property $ \s ->
      not . null . unEntrySelector @Portable $ s

getEntryNameSpec :: Spec
getEntryNameSpec =
  context "when entry selector exists" $
    it "has corresponding representation" . property $ \s ->
      not . T.null . getEntryName @Portable $ s

entrySelectorPfmSpec :: Spec
entrySelectorPfmSpec = do
  describe "Portable" $ do
    context "when entry selectors differ only in case" $
      it "they are equal" $ do
        s <- mkEntrySelector "Foo/Bar.txt"
        s' <- mkEntrySelector "foo/bAR.TXT"
        s `shouldBe` s'
    context "when entry selector is shown" $
      it "looks like its path" $ do
        s <- mkEntrySelector "foo/bar.txt"
        show s `shouldBe` show ("foo" </> "bar.txt")
    context "when entry selectors are compared" $
      it "they are ordered by their case-folded path pieces" . property $
        forAll ((,) <$> selectorGen @Portable <*> selectorGen) $ \(s, s') ->
          compare s s' `shouldBe` comparing foldedPieces s s'

  describe "PosixOnly" $ do
    context "when entry selectors differ only in case" $ do
      it "they are not equal" $ do
        s <- mkEntrySelectorPfm @PosixOnly "Foo/Bar.txt"
        s' <- mkEntrySelectorPfm @PosixOnly "foo/bAR.TXT"
        s `shouldNotBe` s'
      it "they are ordered by their split path pieces" . property $
        forAll ((,) <$> selectorGen @PosixOnly <*> selectorGen) $ \(s, s') ->
          compare s s' `shouldBe` comparing splitPieces s s'

  describe "WindowsOnly" $ do
    context "when entry selectors differ only in case" $ do
      it "they are equal" $ do
        s <- mkEntrySelectorPfm @WindowsOnly "Foo/Bar.txt"
        s' <- mkEntrySelectorPfm @WindowsOnly "foo/bAR.TXT"
        s `shouldBe` s'
    context "when entry selectors are compared" $
      it "they are ordered by their case-folded path pieces" . property $
        forAll ((,) <$> selectorGen @WindowsOnly <*> selectorGen) $ \(s, s') ->
          compare s s' `shouldBe` comparing foldedPieces s s'
  where
    selectorGen :: Platform p => Gen (EntrySelectorPfm p)
    selectorGen = do
      pieces <- listOf1 (listOf1 (elements "aAb -!"))
      maybe selectorGen return (mkEntrySelectorPfm (intercalate "/" pieces))
    splitPieces = fmap T.pack . FP.splitDirectories . unEntrySelector
    foldedPieces = fmap T.toCaseFold . splitPieces

exceptionsSpec :: Spec
exceptionsSpec = do
  it "describe invalid entry selectors" $
    show (InvalidEntrySelector "foo/")
      `shouldBe` "Cannot build selector from \"foo/\""
  it "describe missing entries" $ do
    s <- mkEntrySelector "foo"
    show (EntryDoesNotExist "bar.zip" (SomeEntrySelector s))
      `shouldBe` "No such entry found: \"foo\" in \"bar.zip\""
  it "describe parsing failures" $
    show (ParsingFailed "bar.zip" "Unexpected end")
      `shouldBe` "Parsing of archive structure failed: \n"
        ++ "Unexpected end\nin \"bar.zip\""
  it "describe unsupported compression methods" $
    show (UnsupportedCompressionMethod BZip2)
      `shouldBe` "Encountered a zipfile entry with BZip2 compression, but "
        ++ "zip library does not support it or has been built without "
        ++ "support for it."

decodeCP437Spec :: Spec
decodeCP437Spec = do
  context "when ASCII-compatible subset is used" $
    it "has the same result as decoding UTF-8" . property $
      forAll binASCII $ \bin ->
        decodeCP437 bin `shouldBe` T.decodeUtf8 bin
  context "when non-ASCII subset is used" $
    it "is decoded correctly" $ do
      let c b t = decodeCP437 (B.pack b) `shouldBe` t
      c [0x80 .. 0x9f] "ÇüéâäàåçêëèïîìÄÅÉæÆôöòûùÿÖÜ¢£¥₧ƒ"
      c [0xa0 .. 0xbf] "áíóúñÑªº¿⌐¬½¼¡«»░▒▓│┤╡╢╖╕╣║╗╝╜╛┐"
      c [0xc0 .. 0xdf] "└┴┬├─┼╞╟╚╔╩╦╠═╬╧╨╤╥╙╘╒╓╫╪┘┌█▄▌▐▀"
      c [0xe0 .. 0xff] "αßΓπΣσµτΦΘΩδ∞φε∩≡±≥≤⌠⌡÷≈°∙·√ⁿ²■ "

toMsDosTimeSpec :: Spec
toMsDosTimeSpec = do
  it "encodes the date of every day in the representable range" $
    forM_ [fromGregorian 1980 1 1 .. fromGregorian 2107 12 31] $ \day -> do
      let date = msDosDate (toMsDosTime (UTCTime day 0))
      toGregorian day
        `shouldBe` ( 1980 + fromIntegral (shiftR date 9),
                     fromIntegral (shiftR date 5 .&. 0x0f),
                     fromIntegral (date .&. 0x1f)
                   )
  it "encodes the time of day as timeToTimeOfDay splits it" . property $
    forAll timeOfDayGen $ \dt -> do
      let t = msDosTime (toMsDosTime (UTCTime (fromGregorian 2000 1 1) dt))
          TimeOfDay h m s = timeToTimeOfDay dt
      (h, m, floor (s / 2))
        `shouldBe` ( fromIntegral (shiftR t 11),
                     fromIntegral (shiftR t 5 .&. 0x3f),
                     fromIntegral (t .&. 0x1f) :: Int
                   )

fromFileModeSpec :: Spec
fromFileModeSpec =
  context "UNIX helpers" $ do
    it "toFileMode . fromFileMode == id .&. 0x0fffff" . property $ \mode ->
      (toFileMode . fromFileMode) (fromIntegral mode)
        == fromIntegral (mode .&. (0x0fff :: Word16))
    it "toFileMode == toFileMode . fromFileMode . toFileMode" . property
      $ \mode ->
        toFileMode mode == (toFileMode . fromFileMode . toFileMode) mode

----------------------------------------------------------------------------
-- Primitive editing/querying actions

zipArchiveSpec :: SpecWith FilePath
zipArchiveSpec = do
  context "when primitive operations are performed" $
    it "they work" $ \path -> do
      n <- createArchive path $ do
        var <- newMutVar (0 :: Int)
        forM_ [1 .. 10] $ \i -> modifyMutVar' var (+ i)
        readMutVar var
      n `shouldBe` 55
  context "when actions run through MonadBaseControl" $
    it "keeps their effects" $ \path -> do
      s <- mkEntrySelector "foo"
      createArchive path $ do
        liftBase (return ())
        liftBaseWith (\run -> run (addEntry Store "bar" s)) >>= restoreM
      withArchive path entryContents `shouldReturn` M.singleton s "bar"

createArchiveSpec :: SpecWith FilePath
createArchiveSpec = do
  context "when called with non-existent path and empty recipe" $
    it "creates correct representation of empty archive" $ \path -> do
      createArchive path (return ())
      B.readFile path `shouldReturn` emptyArchive
  context "when called with an occupied path" $
    it "overwrites it" $ \path -> do
      B.writeFile path B.empty
      createArchive path (return ())
      B.readFile path `shouldNotReturn` B.empty
  context "when called with a path to a directory" $
    it "throws the exception of removing it" $ \path -> do
      createDirectory path
      createArchive path (return ()) `shouldThrow` anyIOException

withArchiveSpec :: SpecWith FilePath
withArchiveSpec = do
  context "when called with non-existent path" $
    it "throws 'isDoesNotExistError' exception" $ \path ->
      withArchive path (return ()) `shouldThrow` isDoesNotExistError
  context "when called with occupied path (empty file)" $
    it "throws 'ParsingFailed' exception" $ \path -> do
      B.writeFile path B.empty
      withArchive path (return ())
        `shouldThrow` isParsingFailed
          path
          "Cannot locate end of central directory"
  context "when called with occupied path (empty archive)" $
    it "does not overwrite the file unnecessarily" $ \path -> do
      B.writeFile path emptyArchive
      withArchive path
        $ liftIO
        $ B.writeFile path B.empty
      B.readFile path `shouldNotReturn` emptyArchive
  context "when a missing entry is requested" $
    it "throws 'EntryDoesNotExist' exception" $ \path -> do
      s <- mkEntrySelector "foo"
      createArchive path (return ())
      withArchive path (getEntry s)
        `shouldThrow` (== EntryDoesNotExist path (SomeEntrySelector s))
  context "when the archive spans several disks" $
    it "throws 'ParsingFailed' exception" $ \path -> do
      s <- mkEntrySelector "foo"
      createArchive path (addEntry Store "bar" s)
      patchFile path "PK\x05\x06" 4 (const 1)
      withArchive path (return ())
        `shouldThrow` isParsingFailedWith
          path
          "No support for multi-disk archives"
  context "when the central directory ends with a digital signature" $
    it "reads the entries before it" $ \path -> do
      s <- mkEntrySelector "foo"
      createArchive path (addEntry Store "bar" s)
      b <- B.readFile path
      let (start, ecd) = B.breakSubstring "PK\x05\x06" b
      B.writeFile path (start <> "PK\x05\x05\x00\x00" <> ecd)
      -- The size of the central directory, which grows by that of the
      -- digital signature, fits in the first byte of its field.
      patchFile path "PK\x05\x06" 12 (+ 6)
      withArchive path entryContents `shouldReturn` M.singleton s "bar"
  context "when an entry is encrypted" $
    it "throws 'ParsingFailed' exception" $ \path -> do
      s <- mkEntrySelector "foo"
      createArchive path (addEntry Store "bar" s)
      patchFile path "PK\x01\x02" 8 (.|. 1)
      withArchive path (return ())
        `shouldThrow` isParsingFailedWith
          path
          "Encrypted archives are not supported"
  context "when an entry needs a newer version to extract" $
    it "throws 'ParsingFailed' exception" $ \path -> do
      s <- mkEntrySelector "foo"
      createArchive path (addEntry Store "bar" s)
      patchFile path "PK\x01\x02" 6 (const 64)
      withArchive path (return ())
        `shouldThrow` isParsingFailedWith
          path
          "Version required to extract the archive is 6.4 (can do 6.3)"
  context "when an entry is compressed with an unknown method" $
    it "skips it" $ \path -> do
      [a, b] <- mapM mkEntrySelector ["a", "b"]
      createArchive path (addEntry Store "foo" a >> addEntry Store "bar" b)
      patchFile path "PK\x01\x02" 10 (const 99)
      withArchive path entryContents `shouldReturn` M.singleton b "bar"
  context "when the name of an entry is not valid UTF-8" $
    it "skips it" $ \path -> do
      [a, b] <- mapM mkEntrySelector ["ä", "ö"]
      createArchive path (addEntry Store "foo" a >> addEntry Store "bar" b)
      patchFile path "PK\x01\x02" 46 (const 0xff)
      withArchive path entryContents `shouldReturn` M.singleton b "bar"
  context "when the name of an entry has a backslash" $
    it "takes it for a path separator" $ \path -> do
      s <- mkEntrySelector "foo/bar"
      createArchive path (addEntry Store "baz" s)
      patchFile path "PK\x01\x02" 49 (const 0x5c)
      withArchive path entryContents `shouldReturn` M.singleton s "baz"
  context "when a backslash follows a double dot in the name of an entry" $
    it "skips it" $ \path -> do
      [a, b] <- mapM mkEntrySelector ["aa/foo", "b"]
      createArchive path (addEntry Store "foo" a >> addEntry Store "bar" b)
      patchFile path "PK\x01\x02" 46 (const 0x2e)
      patchFile path "PK\x01\x02" 47 (const 0x2e)
      patchFile path "PK\x01\x02" 48 (const 0x5c)
      withArchive path entryContents `shouldReturn` M.singleton b "bar"
  context "when the local header of an entry is corrupted" $
    it "throws 'ParsingFailed' exception when it is read" $ \path -> do
      s <- mkEntrySelector "foo"
      createArchive path (addEntry Store "bar" s)
      patchFile path "PK\x03\x04" 0 (const 0)
      withArchive path (getEntry s)
        `shouldThrow` isParsingFailedWith
          path
          "Expected signature 67324752, but got: 67324672"

archiveCommentSpec :: SpecWith FilePath
archiveCommentSpec = do
  context "when comment contains a signature that the scan examines" $
    it "rejects the signature and reads the comment" $ \path -> do
      let comment = "PK\x05\x06 is the signature that ends an archive."
      createArchive path (setArchiveComment comment)
      withArchive path getArchiveComment `shouldReturn` Just comment
  context "when new archive is created" $
    it "returns no archive comment" $ \path ->
      createArchive path getArchiveComment `shouldReturn` Nothing
  context "when comment contains end of central directory signature" $
    it "reads it without problems" $ \path -> do
      entries <- createArchive path $ do
        setArchiveComment "I saw you want to have PK\ENQ\ACK here."
        commit
        getEntries
      entries `shouldBe` M.empty
  context "when comment is committed (delete/set)" $
    it "reads it and updates" $ \path ->
      property $ \txt -> do
        comment <- createArchive path $ do
          deleteArchiveComment
          setArchiveComment txt
          commit
          getArchiveComment
        comment `shouldBe` Just txt
  context "when comment is committed (set/delete)" $
    it "reads it and updates" $ \path ->
      property $ \txt -> do
        comment <- createArchive path $ do
          setArchiveComment txt
          deleteArchiveComment
          commit
          getArchiveComment
        comment `shouldBe` Nothing
  context "when pre-existing comment is overwritten" $
    it "returns the new comment" $ \path ->
      property $ \txt txt' -> do
        comment <- createArchive path $ do
          setArchiveComment txt
          commit
          setArchiveComment txt'
          commit
          getArchiveComment
        comment `shouldBe` Just txt'
  context "when pre-existing comment is deleted" $
    it "actually deletes it" $ \path ->
      property $ \txt -> do
        comment <- createArchive path $ do
          setArchiveComment txt
          commit
          deleteArchiveComment
          commit
          getArchiveComment
        comment `shouldBe` Nothing

getEntryDescSpec :: SpecWith FilePath
getEntryDescSpec =
  it "always returns correct description" $ \path ->
    property $ \(EM s desc z) -> do
      desc' <- fromJust <$> createArchive path (z >> commit >> getEntryDesc s)
      desc' `shouldSatisfy` softEq desc

versionNeededSpec :: SpecWith FilePath
versionNeededSpec =
  it "writes correct version that is needed to extract archive" $ \path ->
    -- NOTE for now we check only how version depends on compression method,
    -- it should be mentioned that the version also depends on Zip64 feature
    property $ \(EM s desc z) -> do
      desc' <- fromJust <$> createArchive path (z >> commit >> getEntryDesc s)
      let minVersionZip64 =
            makeVersion $
              if edUncompressedSize desc' >= ffffffff
                || edCompressedSize desc' >= ffffffff
                then [4, 5]
                else [2, 0]
          minVersionCompression = makeVersion $ case edCompression desc of
            Store -> [2, 0]
            Deflate -> [2, 0]
            BZip2 -> [4, 6]
            Zstd -> [6, 3]
          versionNeeded = max minVersionZip64 minVersionCompression
      edVersionNeeded desc' `shouldBe` versionNeeded

addEntrySpec :: SpecWith FilePath
addEntrySpec =
  context "when an entry is added" $ do
    it "is there" $ \path ->
      property $ \m b s -> do
        info <- createArchive path $ do
          addEntry m b s
          commit
          checkEntry' s
          (,) <$> getEntry s <*> (edCompression . (! s) <$> getEntries)
        info `shouldBe` (b, m)
    it "does not add unnecessary zip64 extra fields" $ \path -> do
      property $ \b s ->
        fromIntegral (B.length b) < ffffffff ==> do
          createArchive path (addEntry Store b s)
          bytes <- B.drop (30 + rawSelectorLength s) <$> B.readFile path
          bytes `shouldSatisfy` B.isPrefixOf b

sinkEntrySpec :: SpecWith FilePath
sinkEntrySpec =
  context "when an entry is sunk" $
    it "is there" $ \path ->
      property $ \m b s -> do
        info <- createArchive path $ do
          sinkEntry m (C.yield b) s
          commit
          checkEntry' s
          (,)
            <$> sourceEntry s (CL.foldMap id)
            <*> (edCompression . (! s) <$> getEntries)
        info `shouldBe` (b, m)

loadEntrySpec :: SpecWith FilePath
loadEntrySpec =
  context "when an entry is loaded" $
    it "is there" $ \path ->
      property $ \m b s -> forAll timeT32Gen $ \t -> do
        let vpath = deriveVacant path
        B.writeFile vpath b
        setModificationTime vpath t
        createArchive path $ do
          loadEntry m s vpath
          commit
          checkEntry' s
          liftIO (removeFile vpath)
          saveEntry s vpath
        B.readFile vpath `shouldReturn` b
        modTime <- getModificationTime vpath
        modTime `shouldSatisfy` isCloseTo t

copyEntrySpec :: SpecWith FilePath
copyEntrySpec = do
  context "when entry is copied from another archive" $ do
    it "is there" $ \path ->
      property $ \m b s -> do
        let vpath = deriveVacant path
        createArchive vpath (addEntry m b s)
        info <- createArchive path $ do
          copyEntry vpath s s
          commit
          checkEntry' s
          (,) <$> getEntry s <*> (edCompression . (! s) <$> getEntries)
        info `shouldBe` (b, m)
    it "does not add unnecessary zip64 extra fields" $ \path -> do
      property $ \b s ->
        fromIntegral (B.length b) < ffffffff ==> do
          let vpath = deriveVacant path
          createArchive vpath $ addEntry Store b s
          createArchive path $ copyEntry vpath s s
          bytes <- B.drop (30 + rawSelectorLength s) <$> B.readFile path
          bytes `shouldSatisfy` B.isPrefixOf b
  context "when entry is copied to several entries" $
    it "all of them are there" $ \path -> do
      let vpath = deriveVacant path
      [a, b, c] <- mapM mkEntrySelector ["a", "b", "c"]
      createArchive vpath (addEntry Store "foo" a)
      createArchive path $ do
        copyEntry vpath a b
        copyEntry vpath a c
      withArchive path entryContents
        `shouldReturn` M.fromList [(b, "foo"), (c, "foo")]
  context "when entry is copied over an existing entry" $
    it "replaces it" $ \path -> do
      let vpath = deriveVacant path
      [a, b] <- mapM mkEntrySelector ["a", "b"]
      createArchive vpath (addEntry Store "foo" a)
      createArchive path (addEntry Store "bar" b)
      withArchive path (copyEntry vpath a b)
      withArchive path entryContents
        `shouldReturn` M.fromList [(b, "foo")]
  context "when entry to copy does not exist" $
    it "throws 'EntryDoesNotExist' and leaves no trace" $ \path -> do
      let vpath = deriveVacant path
      [a, b] <- mapM mkEntrySelector ["a", "b"]
      createArchive vpath (return ())
      createArchive path (addEntry Store "foo" a)
      withArchive path (copyEntry vpath b b)
        `shouldThrow` (== EntryDoesNotExist vpath (SomeEntrySelector b))
      withArchive path entryContents `shouldReturn` M.singleton a "foo"
      files <- listDirectory (FP.takeDirectory path)
      files `shouldMatchList` [FP.takeFileName path, FP.takeFileName vpath]
  context "when entry is copied within the same archive" $
    it "keeps the original entry" $ \path -> do
      [a, b] <- mapM mkEntrySelector ["a", "b"]
      createArchive path (addEntry Store "foo" a)
      withArchive path (copyEntry path a b)
      withArchive path entryContents
        `shouldReturn` M.fromList [(a, "foo"), (b, "foo")]

checkEntrySpec :: SpecWith FilePath
checkEntrySpec = do
  context "for entries added via addEntry" $ do
    context "when entry is intact" $
      it "passes the check" $ \path ->
        property $ \m b s ->
          asIO . createArchive path $ do
            addEntry m b s
            commit
            checkEntry' s
    context "when entry is corrupted" $
      it "does not pass the check" $ \path ->
        property $ \b s ->
          not (B.null b) ==> do
            let zip64Length =
                  if fromIntegral (B.length b) >= ffffffff
                    then 20
                    else 0
                headerLength = 30 + rawSelectorLength s + zip64Length
            localFileHeaderOffset <- createArchive path $ do
              addEntry Store b s
              commit
              fromIntegral . edOffset . (! s) <$> getEntries
            withFile path ReadWriteMode $ \h -> do
              hSeek
                h
                AbsoluteSeek
                (localFileHeaderOffset + fromIntegral headerLength)
              byte <- B.map complement <$> B.hGet h 1
              hSeek h RelativeSeek (-1)
              B.hPut h byte
            withArchive path (checkEntry s) `shouldReturn` False
  context "for entries added via sinkEntry" $ do
    context "when entry is intact" $
      it "passes the check" $ \path ->
        property $ \m b s ->
          asIO . createArchive path $ do
            sinkEntry m (C.yield b) s
            commit
            checkEntry' s
    context "when entry is corrupted" $
      it "does not pass the check" $ \path ->
        property $ \b s ->
          not (B.null b) ==> do
            let headerLength = 50 + rawSelectorLength s
            localFileHeaderOffset <- createArchive path $ do
              sinkEntry Store (C.yield b) s
              commit
              fromIntegral . edOffset . (! s) <$> getEntries
            withFile path ReadWriteMode $ \h -> do
              hSeek
                h
                AbsoluteSeek
                (localFileHeaderOffset + fromIntegral headerLength)
              byte <- B.map complement <$> B.hGet h 1
              hSeek h RelativeSeek (-1)
              B.hPut h byte
            withArchive path (checkEntry s) `shouldReturn` False

recompressSpec :: SpecWith FilePath
recompressSpec =
  context "when recompression is used" $
    it "gets recompressed" $ \path ->
      property $ \m m' b s -> do
        info <- createArchive path $ do
          addEntry m b s
          commit
          checkEntry' s
          recompress m' s
          commit
          checkEntry' s
          (,) <$> getEntry s <*> (edCompression . (! s) <$> getEntries)
        info `shouldBe` (b, m')

entryCommentSpec :: SpecWith FilePath
entryCommentSpec = do
  context "when comment is committed (delete/set)" $
    it "reads it and updates" $ \path ->
      property $ \txt s -> do
        comment <- createArchive path $ do
          addEntry Store "foo" s
          deleteEntryComment s
          setEntryComment txt s
          commit
          edComment . (! s) <$> getEntries
        comment `shouldBe` Just txt
  context "when comment is committed (set/delete)" $
    it "reads it and updates" $ \path ->
      property $ \txt s -> do
        comment <- createArchive path $ do
          addEntry Store "foo" s
          setEntryComment txt s
          deleteEntryComment s
          commit
          edComment . (! s) <$> getEntries
        comment `shouldBe` Nothing
  context "when pre-existing comment is overwritten" $
    it "returns the new comment" $ \path ->
      property $ \txt txt' s -> do
        comment <- createArchive path $ do
          addEntry Store "foo" s
          setEntryComment txt s
          commit
          setEntryComment txt' s
          commit
          edComment . (! s) <$> getEntries
        comment `shouldBe` Just txt'
  context "when pre-existing comment is deleted" $
    it "actually deletes it" $ \path ->
      property $ \txt s -> do
        comment <- createArchive path $ do
          addEntry Store "foo" s
          setEntryComment txt s
          commit
          deleteEntryComment s
          commit
          edComment . (! s) <$> getEntries
        comment `shouldBe` Nothing
  context "when pre-existing comment is deleted and set again" $
    it "returns the new comment" $ \path ->
      property $ \txt txt' s -> do
        comment <- createArchive path $ do
          addEntry Store "foo" s
          setEntryComment txt s
          commit
          deleteEntryComment s
          setEntryComment txt' s
          commit
          edComment . (! s) <$> getEntries
        comment `shouldBe` Just txt'

setModTimeSpec :: SpecWith FilePath
setModTimeSpec = do
  context "when mod time is set (after creation)" $
    it "reads it and updates" $ \path ->
      property $ \time s -> do
        modTime <- createArchive path $ do
          addEntry Store "foo" s
          setModTime time s
          commit
          edModTime . (! s) <$> getEntries
        modTime `shouldBe` evenSeconds time
  context "when mod time is set (before creation)" $
    it "has no effect" $ \path ->
      property $ \time time' s ->
        not (isCloseTo time time') ==> do
          modTime <- createArchive path $ do
            setModTime time s
            addEntry Store "foo" s
            commit
            edModTime . (! s) <$> getEntries
          modTime `shouldNotSatisfy` isCloseTo time
  context "when mod time is outside of the representable range" $
    it "is clamped" $ \path -> do
      storedModTime path (UTCTime (fromGregorian 1970 1 1) 1)
        `shouldReturn` UTCTime (fromGregorian 1980 1 1) 0
      storedModTime path (UTCTime (fromGregorian 2110 1 1) 0)
        `shouldReturn` UTCTime (fromGregorian 2107 12 31) 86398
  context "when mod time has a fraction or an odd number of seconds" $
    it "is truncated to an even number of seconds" $ \path ->
      storedModTime path (UTCTime (fromGregorian 2024 2 29) 43211.9)
        `shouldReturn` UTCTime (fromGregorian 2024 2 29) 43210
  context "when mod time is a leap second" $
    it "is stored as the 60th second of the last minute" $ \path ->
      storedModTime path (UTCTime (fromGregorian 2016 12 31) 86400.5)
        `shouldReturn` UTCTime (fromGregorian 2016 12 31) 86400

-- | The modification time that an entry has after it is set to the given
-- one in an archive at the given path.
storedModTime :: FilePath -> UTCTime -> IO UTCTime
storedModTime path time = do
  s <- mkEntrySelector "foo"
  createArchive path $ do
    addEntry Store "foo" s
    setModTime time s
    commit
    edModTime . (! s) <$> getEntries

extraFieldSpec :: SpecWith FilePath
extraFieldSpec = do
  context "when extra field is committed (delete/set)" $
    it "reads it and updates" $ \path ->
      property $ \n b s ->
        n /= 1 ==> do
          efield <- createArchive path $ do
            addEntry Store "foo" s
            deleteExtraField n s
            addExtraField n b s
            commit
            M.lookup n . edExtraField . (! s) <$> getEntries
          efield `shouldBe` Just b
  context "when extra field is committed (set/delete)" $
    it "reads it and updates" $ \path ->
      property $ \n b s ->
        n /= 1 ==> do
          efield <- createArchive path $ do
            addEntry Store "foo" s
            addExtraField n b s
            deleteExtraField n s
            commit
            M.lookup n . edExtraField . (! s) <$> getEntries
          efield `shouldBe` Nothing
  context "when pre-existing extra field is overwritten" $
    it "reads it and updates" $ \path ->
      property $ \n b b' s ->
        n /= 1 ==> do
          efield <- createArchive path $ do
            addEntry Store "foo" s
            addExtraField n b s
            commit
            addExtraField n b' s
            commit
            M.lookup n . edExtraField . (! s) <$> getEntries
          efield `shouldBe` Just b'
  context "when pre-existing extra field is deleted" $
    it "actually deletes it" $ \path ->
      property $ \n b s ->
        n /= 1 ==> do
          efield <- createArchive path $ do
            addEntry Store "foo" s
            addExtraField n b s
            commit
            deleteExtraField n s
            commit
            M.lookup n . edExtraField . (! s) <$> getEntries
          efield `shouldBe` Nothing

  context "when two extra fields are added and one is deleted" $
    it "keeps the other" $ \path ->
      property $ \n n' b b' s ->
        n /= 1 && n' /= 1 && n /= n' ==> do
          efields <- createArchive path $ do
            addEntry Store "foo" s
            addExtraField n b s
            addExtraField n' b' s
            deleteExtraField n s
            commit
            edExtraField . (! s) <$> getEntries
          (M.lookup n efields, M.lookup n' efields)
            `shouldBe` (Nothing, Just b')

setExternalFileAttrsSpec :: SpecWith FilePath
setExternalFileAttrsSpec = do
  context "when an external file attribute is added (after creation)" $
    it "sets a custom external file attribute" $ \path ->
      property $ \attr s -> do
        attr' <- createArchive path $ do
          addEntry Store "foo" s
          setExternalFileAttrs attr s
          commit
          edExternalFileAttrs . (! s) <$> getEntries
        attr' `shouldBe` attr
  context "when the archive is edited (after creation)" $
    it "keeps the external file attributes of other entries" $ \path ->
      property $ \attr s s' -> s /= s' ==> do
        attr' <- createArchive path $ do
          addEntry Store "foo" s
          setExternalFileAttrs attr s
          commit
          addEntry Store "bar" s'
          commit
          edExternalFileAttrs . (! s) <$> getEntries
        attr' `shouldBe` attr

renameEntrySpec :: SpecWith FilePath
renameEntrySpec = do
  context "when renaming after editing of new entry" $
    it "produces correct result" $ \path ->
      property $ \(EM s desc z) s' -> do
        desc' <- createArchive path $ do
          z
          renameEntry s s'
          commit
          (! s') <$> getEntries
        desc' `shouldSatisfy` softEq desc
  context "when renaming existing entry" $
    it "gets renamed" $ \path ->
      property $ \(EM s desc z) s' -> do
        desc' <- createArchive path $ do
          z
          commit
          renameEntry s s'
          commit
          (! s') <$> getEntries
        desc' `shouldSatisfy` softEq desc
  context "when renaming onto an existing entry" $
    it "replaces it" $ \path -> do
      [a, b, c] <- mapM mkEntrySelector ["a", "b", "c"]
      createArchive path $ do
        addEntry Store "foo" a
        addEntry Store "bar" b
      withArchive path $ do
        renameEntry a b
        addEntry Store "baz" c
        renameEntry c a
      withArchive path entryContents
        `shouldReturn` M.fromList [(a, "baz"), (b, "foo")]

  context "when renaming after deleting a comment and an extra field" $
    it "they stay deleted" $ \path ->
      property $ \txt n b s s' ->
        n /= 1 ==> do
          desc <- createArchive path $ do
            addEntry Store "foo" s
            setEntryComment txt s
            addExtraField n b s
            commit
            deleteEntryComment s
            deleteExtraField n s
            renameEntry s s'
            commit
            (! s') <$> getEntries
          (edComment desc, M.lookup n (edExtraField desc))
            `shouldBe` (Nothing, Nothing)
  context "when renaming a missing entry" $
    it "has no effect" $ \path -> do
      [a, b, c] <- mapM mkEntrySelector ["a", "b", "c"]
      createArchive path (addEntry Store "foo" a)
      withArchive path (renameEntry b c)
      withArchive path entryContents `shouldReturn` M.singleton a "foo"

deleteEntrySpec :: SpecWith FilePath
deleteEntrySpec = do
  context "when deleting after editing of new entry" $
    it "produces correct result" $ \path ->
      property $ \(EM s _ z) -> do
        member <- createArchive path $ do
          z
          deleteEntry s
          commit
          doesEntryExist s
        member `shouldBe` False
  context "when deleting existing entry" $
    it "gets deleted" $ \path ->
      property $ \(EM s _ z) -> do
        member <- createArchive path $ do
          z
          commit
          deleteEntry s
          commit
          doesEntryExist s
        member `shouldBe` False
  context "when deleting renamed entry" $
    it "gets deleted" $ \path -> do
      [a, b, c] <- mapM mkEntrySelector ["a", "b", "c"]
      createArchive path $ do
        addEntry Store "foo" a
        addEntry Store "bar" b
      withArchive path $ do
        renameEntry a c
        deleteEntry c
      withArchive path entryContents
        `shouldReturn` M.fromList [(b, "bar")]

forEntriesSpec :: SpecWith FilePath
forEntriesSpec =
  it "affects all existing entries" $ \path -> property $ \(EC m z) txt -> do
    m' <- createArchive path $ do
      z
      commit
      forEntries (setEntryComment txt)
      commit
      getEntries
    let f ed = ed{edComment = Just txt}
    m' `shouldSatisfy` softEqMap (M.map f m)

undoEntryChangesSpec :: SpecWith FilePath
undoEntryChangesSpec =
  it "cancels all actions for specified entry" $
    \path -> property $ \(EM s _ z) -> do
      member <- createArchive path $ do
        z
        undoEntryChanges s
        commit
        doesEntryExist s
      member `shouldBe` False

undoArchiveChangesSpec :: SpecWith FilePath
undoArchiveChangesSpec = do
  it "cancels archive comment editing" $ \path -> property $ \txt -> do
    comment <- createArchive path $ do
      setArchiveComment txt
      undoArchiveChanges
      commit
      getArchiveComment
    comment `shouldBe` Nothing
  it "cancels archive comment deletion" $ \path -> property $ \txt -> do
    comment <- createArchive path $ do
      setArchiveComment txt
      commit
      deleteArchiveComment
      undoArchiveChanges
      commit
      getArchiveComment
    comment `shouldBe` Just txt

undoAllSpec :: SpecWith FilePath
undoAllSpec =
  it "cancels all editing at once" $ \path -> property $ \(EC _ z) txt -> do
    createArchive path (return ())
    withArchive path $ do
      z
      setArchiveComment txt
      undoAll
      liftIO (B.writeFile path B.empty)
    B.readFile path `shouldReturn` B.empty

----------------------------------------------------------------------------
-- Complex construction/restoration

consistencySpec :: SpecWith FilePath
consistencySpec =
  it "can save and restore arbitrary archive" $ \path ->
    property $ \(EC m z) txt -> do
      (txt', m') <- createArchive path $ do
        z
        setArchiveComment txt
        commit
        (,) <$> getArchiveComment <*> getEntries
      txt' `shouldBe` Just txt
      m' `shouldSatisfy` softEqMap m

packDirRecurSpec :: SpecWith FilePath
packDirRecurSpec =
  it "skips what is neither a file nor a directory" $ \path ->
    withSystemTempDirectory "zip-sandbox" $ \dir -> do
      B.writeFile (dir </> "file") "foo"
      createFileLink (dir </> "nowhere") (dir </> "broken-link")
      s <- mkEntrySelector "file"
      createArchive path (packDirRecur Store mkEntrySelector dir)
      withArchive path entryContents `shouldReturn` M.singleton s "foo"

prependedDataSpec :: SpecWith FilePath
prependedDataSpec =
  context "when an archive has data prepended to it" $ do
    it "can be read" $ \path ->
      property $ \(EC m z) prefix -> do
        createArchive path z
        prependTo path prefix
        m' <- withArchive path $ do
          getEntries >>= mapM_ checkEntry' . M.keys
          getEntries
        m' `shouldSatisfy` softEqMap m
    it "keeps the data when the archive is edited" $ \path ->
      property $ \(EC m z) prefix txt -> do
        createArchive path z
        prependTo path prefix
        withArchive path (setArchiveComment txt)
        B.readFile path >>= (`shouldSatisfy` B.isPrefixOf prefix)
        (txt', m') <- withArchive path $ do
          getEntries >>= mapM_ checkEntry' . M.keys
          (,) <$> getArchiveComment <*> getEntries
        txt' `shouldBe` Just txt
        m' `shouldSatisfy` softEqMap m
  where
    prependTo path prefix =
      B.readFile path >>= B.writeFile path . (prefix <>)

packDirRecur'Spec :: SpecWith FilePath
packDirRecur'Spec =
  it "packs arbitrary directory recursively" $ \path ->
    property $
      forAll (downScale arbitrary) $ \contents ->
        withSystemTempDirectory "zip-sandbox" $ \dir -> do
          forM_ contents $ \s -> do
            let item = dir </> unEntrySelector s
            createDirectoryIfMissing True (FP.takeDirectory item)
            B.writeFile item "foo"
          let magicFileAttrs = 123456789
          entries <-
            createArchive path $ do
              packDirRecur'
                Store
                mkEntrySelector
                (setExternalFileAttrs magicFileAttrs)
                dir
              commit
              getEntries
          M.keysSet entries `shouldBe` E.fromList contents
          forM_ (M.elems entries) $ \desc ->
            edExternalFileAttrs desc `shouldBe` magicFileAttrs

unpackIntoSpec :: SpecWith FilePath
unpackIntoSpec = do
  it "unpacks archive contents into directory" $ \path ->
    property $ \(EC m z) ->
      withSystemTempDirectory "zip-sandbox" $ \dir -> do
        createArchive path $ do
          z
          -- Regular files, since what other modes do is tested below.
          forEntries (setExternalFileAttrs (fromFileMode 0o644))
          commit
          unpackInto dir
        selectors <- listDirRecur dir >>= mapM mkEntrySelector
        let x = E.fromList selectors
            y = M.keysSet m
        E.difference x y `shouldBe` E.empty
#ifndef mingw32_HOST_OS
  it "restores permissions except setuid, setgid, and sticky bits" $
    \path -> withSystemTempDirectory "zip-sandbox" $ \dir -> do
      [a, b] <- mapM mkEntrySelector ["a", "b"]
      createArchive path $ do
        addEntry Store "foo" a
        setExternalFileAttrs (fromFileMode 0o751) a
        addEntry Store "bar" b
        setExternalFileAttrs (fromFileMode 0o7755) b
        commit
        unpackInto dir
      modeOf (dir </> "a") `shouldReturn` 0o751
      modeOf (dir </> "b") `shouldReturn` 0o755
  it "leaves permissions alone when the archive records none" $ \path ->
    withSystemTempDirectory "zip-sandbox" $ \dir -> do
      s <- mkEntrySelector "a"
      createArchive path $ do
        addEntry Store "foo" s
        setExternalFileAttrs 0 s
        commit
        unpackInto dir
      writeFile (dir </> "fresh") ""
      fresh <- modeOf (dir </> "fresh")
      modeOf (dir </> "a") `shouldReturn` fresh
  it "creates symbolic links" $ \path ->
    withSystemTempDirectory "zip-sandbox" $ \dir -> do
      [file, link, link'] <-
        mapM mkEntrySelector ["dir/file", "dir/link", "other/link"]
      createArchive path $ do
        addEntry Store "content" file
        addLink "file" link
        addLink "../dir/file" link'
        commit
        unpackInto dir
      getSymbolicLinkTarget (dir </> "dir" </> "link") `shouldReturn` "file"
      B.readFile (dir </> "other" </> "link") `shouldReturn` "content"
  it "skips symbolic links whose targets are unsafe" $ \path ->
    withSystemTempDirectory "zip-sandbox" $ \dir -> do
      links <-
        mapM mkEntrySelector ["abs", "up", "deep/up", "here", "bad", "long"]
      createArchive path $ do
        zipWithM_
          addLink
          [ "/etc/passwd",
            "../outside/file",
            "../../outside",
            ".",
            "\xff",
            B.concat (replicate 2048 "a/")
          ]
          links
        commit
        unpackInto dir
      -- The directory of a link is created before its target is checked.
      listDirectory dir `shouldReturn` ["deep"]
      listDirectory (dir </> "deep") `shouldReturn` []
  it "skips symbolic links that lead out through other links" $ \path ->
    withSystemTempDirectory "zip-sandbox" $ \dir -> do
      [file, link, link'] <- mapM mkEntrySelector ["t/file", "sub/x", "l"]
      createArchive path $ do
        addEntry Store "content" file
        addLink "../t" link
        addLink "sub/x/../../y" link'
        commit
        unpackInto dir
      listDirectory dir >>= (`shouldMatchList` ["sub", "t"])
  it "skips symbolic links that lead out through earlier links" $ \path ->
    withSystemTempDirectory "zip-sandbox" $ \dir -> do
      [file, link, link'] <-
        mapM mkEntrySelector ["a/file", "x/y/sub", "x/y/sub/l"]
      createArchive path $ do
        addEntry Store "content" file
        addLink "../../a" link
        commit
        unpackInto dir
        deleteEntry file
        deleteEntry link
        addLink "../../../q" link'
        commit
        unpackInto dir
      listDirectory (dir </> "a") `shouldReturn` ["file"]
  it "does not write through symbolic links" $ \path ->
    withSystemTempDirectory "zip-sandbox" $ \dir -> do
      [link, file] <- mapM mkEntrySelector ["a", "a/x"]
      createArchive path $ do
        addLink "b" link
        addEntry Store "payload" file
        commit
        unpackInto dir
      pathIsSymbolicLink (dir </> "a") `shouldReturn` False
      B.readFile (dir </> "a" </> "x") `shouldReturn` "payload"
      doesPathExist (dir </> "b") `shouldReturn` False
  it "replaces files and symbolic links when unpacking again" $ \path ->
    withSystemTempDirectory "zip-sandbox" $ \dir -> do
      [a, b, c] <- mapM mkEntrySelector ["a", "b", "c"]
      createArchive path $ do
        addEntry Store "content" a
        setExternalFileAttrs (fromFileMode 0o444) a
        addLink "a" b
        addLink "a" c
        commit
        unpackInto dir
        unpackInto dir
        deleteEntry c
        addEntry Store "new" c
        commit
        unpackInto dir
      B.readFile (dir </> "a") `shouldReturn` "content"
      B.readFile (dir </> "b") `shouldReturn` "content"
      pathIsSymbolicLink (dir </> "c") `shouldReturn` False
      B.readFile (dir </> "c") `shouldReturn` "new"
#endif

----------------------------------------------------------------------------
-- Helpers

-- | Change the size parameter of a generator by dividing it by 2.
downScale :: Gen a -> Gen a
downScale = scale (`div` 2)

-- | Check whether a given exception is 'EntrySelectorException' with a
-- specific path inside.
isEntrySelectorException :: FilePath -> EntrySelectorException -> Bool
isEntrySelectorException path (InvalidEntrySelector p) = p == path

-- | Check whether a given exception is 'ParsingFailed' exception with a
-- specific path and error message inside.
-- | Whether the exception is 'ParsingFailed' for the given path with a
-- message that mentions the given text.
isParsingFailedWith :: FilePath -> String -> ZipException -> Bool
isParsingFailedWith path text (ParsingFailed path' msg) =
  path == path' && text `isInfixOf` msg
isParsingFailedWith _ _ _ = False

isParsingFailed :: FilePath -> String -> ZipException -> Bool
isParsingFailed path msg (ParsingFailed path' msg') =
  path == path' && msg == msg'
isParsingFailed _ _ _ = False

-- | Create a sandbox directory to model some situation in it and run some
-- tests. Note that we're using a new unique sandbox directory for each test
-- case to avoid contamination and it's unconditionally deleted after the
-- test case finishes. The function returns a vacant file path in that
-- directory.
-- | Apply a function to the byte of a file at the given offset from the
-- first occurrence of the given signature.
patchFile :: FilePath -> ByteString -> Int -> (Word8 -> Word8) -> IO ()
patchFile path sig offset f = do
  b <- B.readFile path
  let i = B.length (fst (B.breakSubstring sig b)) + offset
  B.writeFile path $
    B.take i b <> B.singleton (f (B.index b i)) <> B.drop (i + 1) b

#ifndef mingw32_HOST_OS
-- | Add an entry that records a symbolic link with the given target, as
-- @zip --symlinks@ does.
addLink :: ByteString -> EntrySelector -> ZipArchive ()
addLink target s = do
  addEntry Store target s
  setExternalFileAttrs (shiftL 0o120777 16) s

-- | The permissions of a file, with the set-user-ID, set-group-ID, and
-- sticky bits.
modeOf :: FilePath -> IO Unix.FileMode
modeOf path = (.&. 0o7777) . Unix.fileMode <$> Unix.getFileStatus path
#endif

withSandbox :: ActionWith FilePath -> IO ()
withSandbox action = withSystemTempDirectory "zip-sandbox" $ \dir ->
  action (dir </> "foo.zip")

-- | Like 'checkEntry' but automatically aborts the test if the check fails.
checkEntry' :: EntrySelector -> ZipArchive ()
checkEntry' s = do
  r <- checkEntry s
  liftIO (if r then return () else fail "Entry integrity check failed!")

-- | Given a primary name (name of archive), generate a name that does not
-- collide with it.
deriveVacant :: FilePath -> FilePath
deriveVacant = (</> "bar") . FP.takeDirectory

-- | Get the contents of all entries in the archive.
entryContents :: ZipArchive (Map EntrySelector ByteString)
entryContents = getEntries >>= M.traverseWithKey (\s _ -> getEntry s)

-- | Compare times forgiving a minor difference.
-- | The given time with its seconds truncated to an even number, as the
-- MS-DOS format stores them.
evenSeconds :: UTCTime -> UTCTime
evenSeconds (UTCTime day dt) =
  UTCTime day (secondsToDiffTime (2 * (floor dt `div` 2)))

isCloseTo :: UTCTime -> UTCTime -> Bool
isCloseTo a b = abs (diffUTCTime a b) < 2

-- | Compare for equality taking into account only some fields of the
-- 'EntryDescription' record.
softEq :: EntryDescription -> EntryDescription -> Bool
softEq a b =
  edCompression a == edCompression b
    && isCloseTo (edModTime a) (edModTime b)
    && edUncompressedSize a == edUncompressedSize b
    && edComment a == edComment b
    && M.delete 1 (edExtraField a) == M.delete 1 (edExtraField b)
    && edExternalFileAttrs a == edExternalFileAttrs b

-- | Compare two maps describing archive entries in such a way that only
-- some fields in 'EntryDescription' record are tested.
softEqMap ::
  Map EntrySelector EntryDescription ->
  Map EntrySelector EntryDescription ->
  Bool
softEqMap n m = M.null (M.differenceWith f n m)
  where
    f a b = if softEq a b then Nothing else Just a

-- | The canonical representation of an empty Zip archive.
emptyArchive :: ByteString
emptyArchive =
  B.pack
    [ 0x50,
      0x4b,
      0x05,
      0x06,
      0x00,
      0x00,
      0x00,
      0x00,
      0x00,
      0x00,
      0x00,
      0x00,
      0x00,
      0x00,
      0x00,
      0x00,
      0x00,
      0x00,
      0x00,
      0x00,
      0x00,
      0x00
    ]

-- | Recursively list a directory. Do not return paths to empty directories.
listDirRecur :: FilePath -> IO [FilePath]
listDirRecur path = DList.toList <$> go ""
  where
    go adir = do
      let cdir = path </> adir
      raw <- listDirectory cdir
      fmap mconcat . forM raw $ \case
        "" -> return mempty
        "." -> return mempty
        ".." -> return mempty
        x -> do
          let fullx = cdir </> x
              adir' = adir </> x
          isFile <- doesFileExist fullx
          isDir <- doesDirectoryExist fullx
          if isFile
            then return (DList.singleton adir')
            else
              if isDir
                then go adir'
                else return mempty

-- | Constrain the type of the argument monad to 'IO'.
asIO :: IO a -> IO a
asIO = id

-- | Get the length in bytes of an encoded 'EntrySelector'.
rawSelectorLength :: EntrySelector -> Int
rawSelectorLength = B.length . T.encodeUtf8 . getEntryName
