"
I read code in the chunk format, such as a `.st` or `.cs` file, and install it in the image: I evaluate its expressions, create its classes and compile its methods.
`CodeExport` writes the files that I read.

## Entry points

```smalltalk
CodeImporter evaluateString: '2 + 2!'
```

`CodeImporter evaluateFileNamed:` does the same with a file. `CodeImporter chunksFromFileNamed:` answers the chunks without installing them.

Two parsers read the two versions of the format: `ChunkFileFormatParserV100` and `ChunkFileFormatParserV200`. Each kind of declaration is a subclass of `CodeChunk`.

## Interactions with other packages

*Depends on*: `OpalCompiler-Core` to evaluate and compile, `AST-Core`, `Shift-ClassBuilder` and `CodeExport`.

*Used by*: `System-Sources-Files`, `Monticello`, `CodeImport-Commands`, `Ring-ChunkImporter` and `Ring-OldChunkImporter`.
"
Class {
	#name : 'ManifestCodeImport',
	#superclass : 'PackageManifest',
	#category : 'CodeImport-Manifest',
	#package : 'CodeImport',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestCodeImport class >> manuallyResolvedDependencies [

	^ #( #'Collections-Abstract' )
]
