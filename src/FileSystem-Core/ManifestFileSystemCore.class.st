"
I am the core of FileSystem, the library to work with files and directories: the references to files, the operations on them, and what a kind of file system must implement.
I do not know where the files are stored. `FileSystem-Disk`, `FileSystem-Memory` and `FileSystem-Zip` do.

The book *Deep Into Pharo* describes the library in its chapter ""Files with FileSystem"".

## Entry points

- `FileReference` is a path in a file system. It is the object that most code uses, to read, write, copy, delete or list files.
- `FileSystem` is a file system. Get one with `FileSystem disk` or `FileSystem memory`, from the packages above.
- `FileSystemVisitor` and `FileSystemGuide` walk through a tree of directories: the guide chooses the order, and the visitor acts on each entry.

## Interactions with other packages

*Depends on*:
- `FileSystem-Path`, for the paths.
- `Files`, for the primitives, the binary streams and the errors.
- `Zinc-Character-Encoding-Core`, for the streams of characters.

*Used by*: every package that works with files, such as `Compression`, `Monticello`, `Iceberg` and `NewTools-FileBrowser`.

## Extension points

`FileSystemStore` and `FileSystemHandle` are subclassed to add a kind of file system.
"
Class {
	#name : 'ManifestFileSystemCore',
	#superclass : 'PackageManifest',
	#category : 'FileSystem-Core-Manifest',
	#package : 'FileSystem-Core',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestFileSystemCore class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Zinc-Resource-Meta-Core')
]
