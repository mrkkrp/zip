{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveDataTypeable #-}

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
    EntrySelectorException (..),

    -- * Entry description
    EntryDescription (..),
    CompressionMethod (..),

    -- * Archive description
    ArchiveDescription (..),

    -- * Exceptions
    ZipException (..),
  )
where

import Control.Exception (Exception)
import Control.Monad.Catch (MonadThrow (..))
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Char (toUpper)
import Data.Data (Data)
import Data.Function (on)
import Data.List (intercalate)
import Data.Map (Map)
import Data.Maybe (mapMaybe)
import Data.Ord (comparing)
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
data EntrySelector = EntrySelector
  { -- | Path pieces of the relative path inside the archive separated by
    -- forward slashes
    esName :: !Text,
    -- | Case-folded path pieces separated by NUL, so that comparison is
    -- lexicographic by pieces
    esFolded :: !Text
  }

instance Eq EntrySelector where
  (==) = (==) `on` esFolded

instance Ord EntrySelector where
  compare = comparing esFolded

instance Show EntrySelector where
  show = show . unEntrySelector

-- | Create an 'EntrySelector' from a 'FilePath'. To avoid problems with
-- distribution of the archive, characters that some operating systems do
-- not expect in paths are not allowed.
--
-- Argument to 'mkEntrySelector' should pass these checks:
--
--     * 'System.FilePath.Posix.isValid'
--     * 'System.FilePath.Windows.isValid'
--     * it is a relative path without a slash at the end
--     * the binary representation of the normalized path should be no longer
--       than 65535 bytes
--
-- This function can throw an 'EntrySelectorException'.
mkEntrySelector :: MonadThrow m => FilePath -> m EntrySelector
mkEntrySelector path =
  maybe (throwM (InvalidEntrySelector path)) return $
    if isSimplePath name
      then simpleEntrySelector name
      else generalEntrySelector path
  where
    name = T.pack path

-- | Check whether a path is non-empty, neither starts nor ends with a
-- slash, and contains no backslashes and no characters that are invalid on
-- Windows. For such paths 'simpleEntrySelector' is equivalent to
-- 'generalEntrySelector'.
isSimplePath :: Text -> Bool
isSimplePath name =
  case (T.uncons name, T.unsnoc name) of
    (Just (h, _), Just (_, l)) ->
      h /= '/' && l /= '/' && T.all isSimple name
    _ -> False
  where
    isSimple c = c >= ' ' && c `notElem` "\\:*?<>|\""

-- | Create an 'EntrySelector' from a path that satisfies 'isSimplePath'.
simpleEntrySelector :: Text -> Maybe EntrySelector
simpleEntrySelector name =
  if all isValidPiece pieces && B.length (T.encodeUtf8 name') <= 0xffff
    then
      Just $!
        EntrySelector
          { esName = name',
            esFolded =
              T.toCaseFold (T.intercalate (T.singleton '\0') pieces)
          }
    else Nothing
  where
    pieces = filter (not . T.null) (T.split (== '/') name)
    name' = T.intercalate (T.singleton '/') pieces
    isValidPiece piece =
      piece /= T.pack "." && piece /= T.pack ".." && not (isReserved piece)

-- | Check whether a path piece without separators and characters that are
-- invalid on Windows is a reserved device name on Windows.
--
-- NOTE This mirrors 'System.FilePath.Windows.isValid', which is identical
-- in all versions of filepath from 1.4.100.0 to 1.5.5.0.
isReserved :: Text -> Bool
isReserved piece =
  T.compareLength base 6 /= GT && T.map toUpper base `elem` reservedNames
  where
    base = T.dropWhileEnd (== ' ') (T.takeWhile (/= '.') piece)
    reservedNames =
      T.pack
        <$> ["CON", "PRN", "AUX", "NUL", "CLOCK$"]
          ++ [p ++ [n] | p <- ["COM", "LPT"], n <- ['1' .. '9']]

-- | Create an 'EntrySelector' from an arbitrary path.
generalEntrySelector :: FilePath -> Maybe EntrySelector
generalEntrySelector path =
  case mapMaybe f (FP.splitPath path) of
    [] -> Nothing
    pieces ->
      let selector =
            EntrySelector
              { esName = T.pack (intercalate "/" pieces),
                esFolded =
                  T.toCaseFold (T.pack (intercalate "\0" pieces))
              }
          binLength = B.length . T.encodeUtf8 . getEntryName
       in if Posix.isValid path
            && Windows.isValid path
            && not (FP.isAbsolute path || FP.hasTrailingPathSeparator path)
            && ("." `notElem` pieces)
            && (".." `notElem` pieces)
            && binLength selector <= 0xffff
            then Just selector
            else Nothing
  where
    f x =
      case filter (not . FP.isPathSeparator) x of
        [] -> Nothing
        xs -> Just xs

-- | Restore a relative path from 'EntrySelector'. Every 'EntrySelector'
-- corresponds to a 'FilePath'.
unEntrySelector :: EntrySelector -> FilePath
unEntrySelector =
  FP.joinPath . fmap T.unpack . T.split (== '/') . esName

-- | Get an entry name in the form that is suitable for writing to a file
-- header, given an 'EntrySelector'.
getEntryName :: EntrySelector -> Text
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

-- | The bad things that can happen when you use the library.
data ZipException
  = -- | Thrown when you try to get the contents of a non-existing entry
    EntryDoesNotExist FilePath EntrySelector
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
