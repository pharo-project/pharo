"
I read a file of code in the chunk format and make a Ring model of what it defines, without changing the image.

`RGChunkImporter fromFileNamed:` and `RGChunkImporter fromStream:` do it. `CodeImport` is the package that installs such code in the image.

## Interactions with other packages

*Depends on*: `CodeImport` to cut the file into chunks, and `Ring-Core` for the model. A few of my methods still use the old model of `Ring-Definitions-Core`.

*Used by*: `Ring-Core` and `Calypso-Ring`, to compile a class definition in a model.
"
Class {
	#name : 'ManifestRingChunkImporter',
	#superclass : 'PackageManifest',
	#category : 'Ring-ChunkImporter-Manifest',
	#package : 'Ring-ChunkImporter',
	#tag : 'Manifest'
}
