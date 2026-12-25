{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Module      :  Codec.Archive.Zip.Internal.Type
-- Copyright   :  © 2016–present Mark Karpov
-- License     :  BSD 3 clause
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- Types used by the package.
module Codec.Archive.Zip.Internal.Type
  ( -- * Entry selector
    EntrySelector,
    mkEntrySelector,
    unEntrySelector,
    getEntryName,
    EntrySelectorPfm,
    mkEntrySelectorPfm,
    Portability (..),
    Platform (..),
    EntrySelectorException (..),

    -- * Entry description
    EntryDescription (..),
    CompressionMethod (..),

    -- * Archive description
    ArchiveDescription (..),

    -- * Exceptions
    ZipException (..),
    SomeEntrySelector (..),
  )
where

import Control.Exception (Exception)
import Control.Monad.Catch (MonadThrow (..))
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Data (Data)
import Data.Function (on)
import Data.List (intercalate)
import Data.Map (Map)
import Data.Ord (comparing)
import Data.Proxy
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Time.Clock (UTCTime)
import Data.Version (Version)
import Data.Word (Word16, Word32)
import Numeric.Natural
import System.FilePath qualified as FP
import System.FilePath.Posix qualified as Posix
import System.FilePath.Windows qualified as Windows

-- | Represents portability constraints, which allows encoding
-- portability information in the type system using @DataKinds@.
data Portability = Portable | PosixOnly | WindowsOnly
  deriving (Eq, Show)

class Platform (pfm :: Portability) where
  platform :: proxy pfm -> Portability

instance Platform Portable where
  platform _ = Portable

instance Platform PosixOnly where
  platform _ = PosixOnly

instance Platform WindowsOnly where
  platform _ = WindowsOnly

-- | Is this path valid and portable on the desired platforms?
isValidPath :: Portability -> FilePath -> Bool
isValidPath pfm path =
  (pfm == WindowsOnly || Posix.isValid path)
    && (pfm == PosixOnly || Windows.isValid path)

-- | Does this path begin with a Windows drive or a filesystem root?
hasDriveOrRoot :: Portability -> FilePath -> Bool
hasDriveOrRoot PosixOnly path = Posix.hasDrive path
hasDriveOrRoot WindowsOnly path =
  Windows.hasDrive path
    || any Windows.isPathSeparator (take 1 path)
hasDriveOrRoot Portable path =
  hasDriveOrRoot PosixOnly path
    || hasDriveOrRoot WindowsOnly path

-- | Split a path into its component pieces. If the portability is
-- `PosixOnly` or `WindowsOnly`, then we assume the input is a POSIX
-- file path or Windows file path respectively. If the portability is
-- `Portable`, we parse the path according to the local platform
-- defaults.
splitDirectories :: Portability -> FilePath -> [FilePath]
splitDirectories Portable = FP.splitDirectories
splitDirectories PosixOnly = Posix.splitDirectories
splitDirectories WindowsOnly = Windows.splitDirectories

-- | Convert a path to folded case if necessary for comparisons on the
-- requested platforms. Otherwise, do nothing.
toComparable :: Portability -> Text -> Text
toComparable PosixOnly = id
toComparable _ = T.toCaseFold

----------------------------------------------------------------------------
-- Entry selector

-- | This data type serves for naming and selection of archive entries. It
-- can be created only with the help of the smart constructor
-- 'mkEntrySelector', and it's the only “key” that can be used to refer to
-- files in the archive or to name new archive entries.
--
-- The abstraction is crucial for ensuring that created archives are
-- portable across operating systems, file systems, and platforms. Since on
-- some operating systems, file paths are case-insensitive, this selector is
-- also case-insensitive. It makes sure that only relative paths are used to
-- name files inside the archive, as recommended in the specification. It
-- also guarantees that forward slashes are used when the path is stored
-- inside the archive for compatibility with Unix-like operating systems (as
-- recommended in the specification). On the other hand, it can be rendered
-- as an ordinary relative file path in OS-specific format when needed.
type EntrySelector = EntrySelectorPfm 'Portable

-- | This data type underlies `EntrySelector`, but records platform
-- compatibility information in the form of a phantom type parameter.
-- This prevents selectors with different platform compatibility
-- constraints from being combined in the same archive.
data EntrySelectorPfm (p :: Portability) = EntrySelector
  { -- | Path pieces of the relative path inside the archive separated by
    -- forward slashes
    esName :: !Text,
    -- | Case-folded path pieces separated by NUL, so that comparison is
    -- lexicographic by pieces
    esFolded :: !Text
  }

instance Eq (EntrySelectorPfm p) where
  (==) = (==) `on` esFolded

instance Ord (EntrySelectorPfm p) where
  compare = comparing esFolded

instance Show (EntrySelectorPfm p) where
  show = show . unEntrySelector

-- | Create an 'EntrySelector' from a 'FilePath'. To avoid problems with
-- distribution of the archive, characters that some operating systems do
-- not expect in paths are not allowed.
--
-- Argument to 'mkEntrySelector' should pass these checks:
--
--     * 'System.FilePath.Posix.isValid'
--     * 'System.FilePath.Windows.isValid'
--     * it is a relative path, without a drive, such as @c:@, and without
--       a slash or a backslash at the start, on every platform
--     * it has no slash at the end
--     * the binary representation of the normalized path should be no longer
--       than 65535 bytes
--
-- This function can throw an 'EntrySelectorException'.
mkEntrySelector :: MonadThrow m => FilePath -> m EntrySelector
mkEntrySelector = mkEntrySelectorPfm

mkEntrySelectorPfm ::
  forall p m. (Platform p, MonadThrow m) => FilePath -> m (EntrySelectorPfm p)
mkEntrySelectorPfm path =
  if isValidPath pfm path
    && not (hasDriveOrRoot pfm path)
    && not (FP.hasTrailingPathSeparator path)
    && ("." `notElem` pieces)
    && (".." `notElem` pieces)
    && isBackslashFree selector
    && binLength selector <= 0xffff
    then pure selector
    else throwM (InvalidEntrySelector path)
  where
    pfm = platform (Proxy @p)
    pieces = splitDirectories pfm path
    selector =
      EntrySelector
        { esName = (T.pack . intercalate "/") pieces,
          esFolded = (toComparable pfm . T.pack . intercalate "\0") pieces
        }
    isBackslashFree = not . T.elem '\\' . getEntryName
    binLength = B.length . T.encodeUtf8 . getEntryName

-- | Restore a relative path from 'EntrySelector'. Every 'EntrySelector'
-- corresponds to a 'FilePath'.
unEntrySelector :: EntrySelectorPfm p -> FilePath
unEntrySelector =
  FP.joinPath . fmap T.unpack . T.split (== '/') . esName

-- | Get an entry name in the form that is suitable for writing to a file
-- header, given an 'EntrySelector'.
getEntryName :: EntrySelectorPfm p -> Text
getEntryName = esName

-- | The problems you can have with an 'EntrySelector'.
newtype EntrySelectorException
  = -- | 'EntrySelector' cannot be created from this path
    InvalidEntrySelector FilePath
  deriving (Eq, Ord)

instance Show EntrySelectorException where
  show (InvalidEntrySelector path) = "Cannot build selector from " ++ show path

instance Exception EntrySelectorException

----------------------------------------------------------------------------
-- Entry description

-- | The information about an archive entry that can be stored in a zip
-- archive. It does not mirror the local file header or the central directory
-- file header, but their binary representations can be built given this data
-- structure and the archive contents.
data EntryDescription = EntryDescription
  { -- | Version made by
    edVersionMadeBy :: Version,
    -- | Version needed to extract
    edVersionNeeded :: Version,
    -- | Compression method
    edCompression :: CompressionMethod,
    -- | Last modification date and time
    edModTime :: UTCTime,
    -- | CRC32 check sum
    edCRC32 :: Word32,
    -- | Size of compressed entry
    edCompressedSize :: Natural,
    -- | Size of uncompressed entry
    edUncompressedSize :: Natural,
    -- | Absolute offset of local file header
    edOffset :: Natural,
    -- | Entry comment
    edComment :: Maybe Text,
    -- | All extra fields found
    edExtraField :: Map Word16 ByteString,
    -- | External file attributes
    --
    -- @since 1.2.0
    edExternalFileAttrs :: Word32
  }
  deriving (Eq, Show)

-- | The supported compression methods.
data CompressionMethod
  = -- | Store file uncompressed
    Store
  | -- | Deflate
    Deflate
  | -- | Compressed using BZip2 algorithm
    BZip2
  | -- | Compressed using Zstandard algorithm
    --
    -- @since 1.6.0
    Zstd
  deriving (Show, Read, Eq, Ord, Enum, Bounded, Data)

----------------------------------------------------------------------------
-- Archive description

-- | The information about the archive as a whole.
data ArchiveDescription = ArchiveDescription
  { -- | The comment of the entire archive
    adComment :: Maybe Text,
    -- | Absolute offset of the start of central directory
    adCDOffset :: Natural,
    -- | The size of central directory record
    adCDSize :: Natural
  }
  deriving (Show, Read, Eq, Ord, Data)

----------------------------------------------------------------------------
-- Exceptions

-- | Wrapper for any kind of 'EntrySelectorP'. Useful in exception
-- types where we no longer care about the platform type information.
data SomeEntrySelector = forall pfm. SomeEntrySelector (EntrySelectorPfm pfm)

instance Eq SomeEntrySelector where
  (SomeEntrySelector s1) == (SomeEntrySelector s2) =
    esFolded s1 == esFolded s2

instance Ord SomeEntrySelector where
  compare (SomeEntrySelector s1) (SomeEntrySelector s2) =
    compare (esFolded s1) (esFolded s2)

instance Show SomeEntrySelector where
  show (SomeEntrySelector s1) =
    show (unEntrySelector s1)

-- | The bad things that can happen when you use the library.
data ZipException
  = -- | Thrown when you try to get the contents of a non-existing entry
    EntryDoesNotExist FilePath SomeEntrySelector
  | -- | Thrown when attempting to decompress an entry compressed with an
    -- unsupported compression method or the library is compiled without
    -- support for it.
    --
    -- @since 2.0.0
    UnsupportedCompressionMethod CompressionMethod
  | -- | Thrown when archive structure cannot be parsed.
    ParsingFailed FilePath String
  deriving (Eq, Ord)

instance Show ZipException where
  show (EntryDoesNotExist file s) =
    "No such entry found: " ++ show s ++ " in " ++ show file
  show (ParsingFailed file msg) =
    "Parsing of archive structure failed: \n" ++ msg ++ "\nin " ++ show file
  show (UnsupportedCompressionMethod method) =
    "Encountered a zipfile entry with "
      ++ show method
      ++ " compression, but "
      ++ "zip library does not support it or has been built without support for it."

instance Exception ZipException
