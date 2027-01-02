"
I write code in the chunk format, where pieces of source text are separated by exclamation marks. It is the format of the files made by a file out, and of the sources and changes files of the image.
`CodeImport` reads what I write.

## Entry points

- `Fileouter` files out packages, classes and methods, as in `Fileouter fileoutPackage: aPackage`.
- `CodeExporterV100` writes the elements one by one on a stream. `CodeExporterV200` writes the class definitions in the second version of the format.
- `ChunkWriteStream` writes raw chunks.

## Interactions with other packages

*Used by*: `Epicea` for its logs, `System-SourcesCondenser`, `System-Sources-Files`, `CodeImport` and the file out commands of `SystemCommands-PackageCommands`.
"
Class {
	#name : 'ManifestCodeExport',
	#superclass : 'PackageManifest',
	#category : 'CodeExport-Manifest',
	#package : 'CodeExport',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestCodeExport class >> manuallyResolvedDependencies [
	^ #(#'Collections-Abstract')
]
