"
I read and write the source code of the methods in the .sources and .changes files. The first holds the code of the Pharo release, and the second the code compiled since.

## Entry points

`SourcesManager current` answers the current manager, usually a `FilesSourcesManager`. Its class comment explains the format of the files and the source pointers.

## Interactions with other packages

*Depends on*: `CodeImport` and `CodeExport` for the chunk format, and `FileSystem-Disk`.

*Used by*: `System-SourcesCondenser`, which makes the files smaller, and `System-Changes`, which reads the versions of a method.

## Extension points

`SourcesManager` and `NoSourcesManager` are in `Kernel`, so an image runs without me: its methods then have no source file. Another storage of the sources is a subclass of `SourcesManager`.
"
Class {
	#name : 'ManifestSystemSourcesFiles',
	#superclass : 'PackageManifest',
	#category : 'System-Sources-Files-Manifest',
	#package : 'System-Sources-Files',
	#tag : 'Manifest'
}
