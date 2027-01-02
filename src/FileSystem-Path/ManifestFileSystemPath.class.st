"
I hold the paths of FileSystem: `AbsolutePath`, `RelativePath`, and `UNCNetworkPath` for the network paths of Windows.
A path only knows its names. It does not know if the file exists, nor in which file system it is. This is the job of `FileReference`, in `FileSystem-Core`, which most code should use instead of me.

The book *Deep Into Pharo* describes the library in its chapter ""Files with FileSystem"".

## Interactions with other packages

*Used by*: `FileSystem-Core`, `FileSystem-Disk` and `Iceberg`.

My tests are in `FileSystem-Core-Tests`.
"
Class {
	#name : 'ManifestFileSystemPath',
	#superclass : 'PackageManifest',
	#category : 'FileSystem-Path-Manifest',
	#package : 'FileSystem-Path',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestFileSystemPath class >> manuallyResolvedDependencies [
	^ #(#'Collections-Abstract')
]
