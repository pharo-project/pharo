"
I hold a file system that lives in the memory of the image, with the same messages as the one of the disk. Get one with `FileSystem memory`.

It is made for tests: they write no temporary files, they are faster, and they run where the disk is read only.

The book *Deep Into Pharo* describes the library in its chapter ""Files with FileSystem"".

## Interactions with other packages

*Depends on*: `FileSystem-Core`, which I complete with a store in memory.

*Used by*: `FileSystem-Zip`, which subclasses my classes, and many test packages.

I also add `Stdio class>>#useMemoryStreams`, which replaces the standard streams by streams in memory.
"
Class {
	#name : 'ManifestFileSystemMemory',
	#superclass : 'PackageManifest',
	#category : 'FileSystem-Memory-Manifest',
	#package : 'FileSystem-Memory',
	#tag : 'Manifest'
}
