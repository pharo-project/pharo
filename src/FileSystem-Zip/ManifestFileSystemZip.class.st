"
I open a ZIP archive as a file system, so that its content is read and changed with the same messages as the files of the disk.

`FileSystem zip: aReference` answers the file system. Send it `open` before use, and `close` to write the changes in the archive.

The book *Deep Into Pharo* describes the library in its chapter ""Files with FileSystem"".

## Interactions with other packages

*Depends on*:
- `Compression`, for the archive.
- `FileSystem-Memory`: my store is a store in memory, filled from the archive.

*Used by*: `Graphics-Icons`, to read the icon packs.

`BaselineOfCompression` loads me, not `BaselineOfFileSystem`.
"
Class {
	#name : 'ManifestFileSystemZip',
	#superclass : 'PackageManifest',
	#category : 'FileSystem-Zip-Manifest',
	#package : 'FileSystem-Zip',
	#tag : 'Manifest'
}
