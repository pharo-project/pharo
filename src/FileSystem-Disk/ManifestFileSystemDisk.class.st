"
I give access to the files of the disk, on each operating system, and to the well-known places on it, such as the home directory or the directory of the image.

The book *Deep Into Pharo* describes the library in its chapter ""Files with FileSystem"".

## Entry points

- `FileSystem disk` is the file system of the disk.
- `asFileReference`, sent to a string or a path, answers a file of the disk.
- `FileLocator` is a reference relative to a known place, which stays valid when the image moves to another computer: `FileLocator home`, `FileLocator temp`, `FileLocator imageDirectory`.

## Interactions with other packages

*Depends on*:
- `FileSystem-Core`, which I complete with a store for the disk.
- `Files`, for the primitives on files.
- `System-Platforms`, to know the operating system.

*Used by*: `Iceberg`, `NewTools-FileBrowser`, `PharoSettings`, `FreeType` and `System-Sources-Files`.

## Extension points

- `DiskStore` has one subclass for each operating system. The one whose `isActiveClass` answers true is used.
- A method with the pragma `<origin>` in a `FileSystemResolver` adds a place that `FileLocator` can find.
"
Class {
	#name : 'ManifestFileSystemDisk',
	#superclass : 'PackageManifest',
	#category : 'FileSystem-Disk-Manifest',
	#package : 'FileSystem-Disk',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestFileSystemDisk class >> manuallyResolvedDependencies [
	^ #(#'Collections-Abstract')
]
