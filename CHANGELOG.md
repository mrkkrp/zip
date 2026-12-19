## Unreleased

* On Unix-like systems, `mkEntrySelector` now rejects paths with a
  backslash. Previously, it kept backslashes in entry names, where archive
  tools on Windows take them for path separators. On Windows, backslashes
  are path separators, as before. When an archive is read, backslashes in
  entry names are now taken for slashes on every platform, since some
  archivers separate path components with them, although the
  specification does not allow that. [Issue
  165](https://github.com/mrkkrp/zip/issues/165).

## Zip 2.4.0

* On Unix-like systems, `unpackInto` now restores the permissions that
  archives record, except the set-user-ID, set-group-ID, and sticky bits,
  and creates the symbolic links that they record, as `zip --symlinks`
  does. A link whose target is absolute, does not lead to a path inside the
  directory, or has `..` components after other components is skipped.
  Files and links in the way of entries are replaced rather than written
  through. [Issue 90](https://github.com/mrkkrp/zip/issues/90).

* Editing an archive no longer resets the external file attributes, which
  hold Unix permissions, of the entries that it copies, and renaming an
  entry no longer drops the external file attributes set for it before the
  next commit. [PR 163](https://github.com/mrkkrp/zip/pull/163).

* `mkEntrySelector` now rejects paths with a drive, such as `c:foo`, and
  paths that start with a backslash on every platform, and paths that
  start with a slash on Windows too. Entries with such names are skipped
  when an archive is read, as entries with other invalid names are.
  Previously, on Windows, `unpackInto` wrote an entry named `c:foo` into
  the current directory of drive C rather than into the directory that it
  was given. [PR 164](https://github.com/mrkkrp/zip/pull/164).

* Support archives with data prepended to them, such as self-extracting
  executables, also when the offsets recorded in them do not account for
  the prepended data. Previously, such archives could not be read, and
  editing an archive dropped the data that preceded it. [Issue
  46](https://github.com/mrkkrp/zip/issues/46).

* `withArchive` now throws `ParsingFailed` for archives with encrypted
  entries or entries that need a newer version to extract. Previously, it
  treated the archive as if it ended before the first such entry. [PR
  162](https://github.com/mrkkrp/zip/pull/162).

* Encoding a modification time in the MS-DOS format now allocates about
  500 bytes, rather than up to 3 KB, whatever the time. [PR
  161](https://github.com/mrkkrp/zip/pull/161).

## Zip 2.3.0

* Fix a space leak in `commit` that caused sources of entries added via
  `sinkEntry` to be retained while they were being consumed. [Issue
  135](https://github.com/mrkkrp/zip/issues/135).

* Fix a test failure on platforms with 32-bit `time_t`. [Issue
  124](https://github.com/mrkkrp/zip/issues/124).

* Clamp modification times to the range representable in the MS-DOS
  format, from 1980-01-01 to 2107-12-31. Previously, out-of-range years
  wrapped around, e.g. files modified on 1970-01-01 were stored as
  modified on 2098-01-01. [PR
  148](https://github.com/mrkkrp/zip/pull/148).

* Make `getEntry` take time linear in the size of the entry. Previously, it
  was quadratic, e.g. it took 46 seconds for an entry of 256 MB. [PR
  149](https://github.com/mrkkrp/zip/pull/149).

* Make adding, renaming, and deleting entries in an existing archive take
  logarithmic time in the number of its entries per action. Previously, it
  was linear, e.g. renaming 4000 entries in an archive with 54546 entries
  took 158 seconds instead of 4. [PR
  150](https://github.com/mrkkrp/zip/pull/150).

* Fix copying an entry to several entries, copying an entry within the
  same archive, copying or renaming an entry onto an existing entry, and
  deleting a renamed entry. Previously, these actions could lose entries or
  have no effect. [PR 150](https://github.com/mrkkrp/zip/pull/150).

* The `paCopyEntry` field of `ProducingActions` is now keyed by the name of
  the entry to produce, and the `Map` that `copyEntries` takes now maps
  names in the new archive to original names. Both live in
  `Codec.Archive.Zip.Internal`. [PR
  150](https://github.com/mrkkrp/zip/pull/150).

* Store entry selectors as `Text` instead of lists of case-insensitive
  `String`s, which reduces memory use and speeds up all operations on
  archives with many entries. For instance, scanning an archive with 54546
  entries now takes half the time and memory. The `case-insensitive`
  dependency is dropped. [PR 151](https://github.com/mrkkrp/zip/pull/151).

* Make `unpackInto` create directories for entries as it extracts them
  instead of collecting all directory paths upfront, which reduces its peak
  memory use. [Issue 80](https://github.com/mrkkrp/zip/issues/80).

* Make `commit` reuse the entries of the archive being edited instead of
  scanning it again, and stop retaining them while the new archive is
  scanned. For instance, editing an archive with 54546 entries now takes
  20% less time and 15% less peak memory. Consequently, `copyEntries` in
  `Codec.Archive.Zip.Internal` now takes the entries of the archive to copy
  from. [PR 153](https://github.com/mrkkrp/zip/pull/153).

* Make the pending actions created by `loadEntry`, and hence by
  `packDirRecur`, retain neither a `String` path nor a file status buffer
  per file. For instance, packing a directory with 54546 files now peaks
  at 61 MB of live data instead of 336 MB. The lower bound of `filepath` is
  now 1.4.100. [PR 154](https://github.com/mrkkrp/zip/pull/154).

* Compress `Deflate` entries at level 6, which is the default of zlib and
  Info-ZIP, instead of level 9. Compression is now up to 2.8 times faster,
  while the compressed data grows by 0.5–1.5%. [PR
  156](https://github.com/mrkkrp/zip/pull/156).

* Reduce the number of system calls per entry. `unpackInto` and `commit`
  open each archive to read entries from only once, `loadEntry` no longer
  resolves symbolic links in the path of the file to add, and fewer file
  status queries are made when packing directories. For instance,
  unpacking an archive with 54546 entries now takes 3.8 seconds instead of
  4.6, and changing its comment 1.5 seconds instead of 2.1. [PR
  157](https://github.com/mrkkrp/zip/pull/157).

* Add a `PrimMonad` instance for `ZipArchive`. [Issue
  79](https://github.com/mrkkrp/zip/issues/79).

## Zip 2.2.2

* Make `sourceEntry` close file handles promptly. [Issue
  142](https://github.com/mrkkrp/zip/issues/142).

## Zip 2.2.1

* Don't add Zip64 fields when copying entries from another archive
  unless the source entry has them. [PR
  128](https://github.com/mrkkrp/zip/pull/128).

## Zip 2.2.0

* Skip the addition of Zip64 extra fields when sufficiently short strict
  input is provided (e.g. via `addEntry`). [Issue
  126](https://github.com/mrkkrp/zip/issues/126).

## Zip 2.1.0

* Exposed `Codec.Archive.Zip.Internal` and `Codec.Archive.Zip.Internal.Type`
  modules. [PR 115](https://github.com/mrkkrp/zip/pull/115).

* Derived `Show` for `EntryDescription`. [PR
  115](https://github.com/mrkkrp/zip/pull/115).

## Zip 2.0.1

* Fixed corruption of large entries when zip64 is used. [Issue
  111](https://github.com/mrkkrp/zip/issues/111).

## Zip 2.0.0

* Unified `BZip2Unsupported` and `ZstdUnsupported` into a single data
  constructor `UnsupportedCompressionMethod` with a `CompressionMethod`
  field.

## Zip 1.7.2

* Now the ZIP64 extra field is only written when it is necessary. Previously
  it was written unconditionally and it confused some tools.

## Zip 1.7.1

* Fixed compilation with zstd and/or bzip2 disabled.

## Zip 1.7.0

* Set user permissions on linux platform as follows: if an existing file is
  added, use its permissions; if an entry is generated from a bytestring or
  a stream, use 0600. This behavior mimics the zip utility.

## Zip 1.6.0

* Added support for Zstandard (zstd) compression

* Added a Cabal flag `-fdisable-zstd` to remove the zstd C library
  dependency and hence support for Zstd entries.

## Zip 1.5.0

* Added the `packDirRecur'` function.

* Dropped support for GHC 8.4.

## Zip 1.4.1

* Fixed the build on Mac.

## Zip 1.4.0

* The “version made by” info inside archive now correctly sets Unix as the
  OS that produced the archive when the library is compiled on Unix. This
  allows other utilities such as `unzip` to read and correctly restore file
  permissions. [Issue 62](https://github.com/mrkkrp/zip/issues/62).

* Added the `Codec.Archive.Zip.Unix` module.

## Zip 1.3.2

* Fix a bug where removing a temporary file failed in the prescence of
  async exceptions.

## Zip 1.3.1

* The test suite is now faster.

## Zip 1.3.0

* Dropped support for GHC 8.2 and older.

* Added a Cabal flag `-fdisable-bzip2` to remove the bzip2 C library
  dependency and hence support for BZip2 entries.

## Zip 1.2.0

* Added the `setExternalFileAttrs` function and the `edExternalFileAttrs`
  field in the `EntryDescription` record.

## Zip 1.1.0

* Made `saveEntry` and `unpackInto` restore modification time of files.

## Zip 1.0.0

* Works with `conduit-1.3.0`, `conduit-extra-1.3.0`, `resourcet-1.2.0` and
  `bzlib-conduit-0.3.0`.

* Stop depending on `path`, `path-io`, and `plub-b`.

* Made the module `Codec.Archive.Zip.Type` non-public.

* Remove derived instances of `Data` and `Generic` for `EntrySelector` not
  to expose its inner structure.

* Change signature of the `loadEntry` function, its second argument is now
  just `EntrySelector` of the entry to add.

* The second argument of `packDirRecur` now receives paths that are relative
  to the root of the directory we pack.

## Zip 0.2.0

* Added `MonadBase` and `MonadBaseControl` instances for the `ZipArchive`
  monad. Also exported the `ZipState` type without revealing its data
  constructor and records.

* Dropped `MonadThrow` and `MonadCatch` constraints for `createArchive` and
  `withArchive`.

## Zip 0.1.11

* Minor refactoring.

* Improved documentation and metadata.

## Zip 0.1.10

* Made `getEntrySource` polymorphic in terms of the `Source` it returns.

* Numerous cosmetic corrections to the docs.

* Derived `Eq` and `Ord` for `EntrySelectorException` and `ZipException`.

## Zip 0.1.9

* Fixed a bug with modification time serialization on 32 bit systems.

## Zip 0.1.8

* Fixed a bug that caused `zip` to write incorrect number of entries
  (instead of `0xffff`) in central directory when Zip64 feature is enabled.

## Zip 0.1.7

* Fix literal overflows on 32 bit systems.

## Zip 0.1.6

* Allowed `time-1.7`.

* Fixed an issue when empty archives with Zip 64 feature enabled could not
  be read (the “Parsing of archive structure failed: Cannot locate end of
  central directory”).

## Zip 0.1.5

* Switched to using `withBinaryFile` instead of `withFile`, because the
  latter does nasty conversions on Windows, see docs for `openBinaryFile`.

## Zip 0.1.4

* Added several simple code examples in `Codec.Archive.Zip`.

* Derived `Typeable`, `Data`, `Generic` for `EntrySelector`.

* Derived `Typeable` for `EntryDescription`.

* Derived `Show`, `Ord`, `Bounded`, `Data`, and `Typeable` for
  `CompressionMethod`.

* Derived `Read`, `Ord`, `Typeable`, and `Data` for `ArchiveDescription`.

## Zip 0.1.3

* Improved speed of detection of invalid archives.

* Introduced `getEntrySource` function.

## Zip 0.1.2

* Relaxed dependency on `semigroups`.

* Added explicit check of “version needed to extract”, so if archive uses
  some advanced features that we do not support yet, parsing fails.

* Value of “version needed to extract” field is now calculated dynamically
  with respect to actually used features, e.g. if you just store or deflate
  a not very big file, `2.0` version will be written (previously we wrote
  `4.6` unconditionally). This is needed to avoid scaring tools that can
  only handle basic Zip archives.

## Zip 0.1.1

* Make decoding of CP437 faster.

## Zip 0.1.0

* Initial release.
