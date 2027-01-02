"
I read a file of code in the chunk format and describe what it defines with the old Ring model, of `Ring-Definitions-Core`.
I am deprecated: `Ring-ChunkImporter` does the same with the present model.

## Interactions with other packages

*Depends on*: `CodeImport`, which reads the chunks.

*Used by*: `Monticello` to read the source of `.mcz` files, and `Tool-ExternalBrowser`. I cannot be removed before they change.
"
Class {
	#name : 'ManifestRingOldChunkImporter',
	#superclass : 'PackageManifest',
	#category : 'Ring-OldChunkImporter-Manifest',
	#package : 'Ring-OldChunkImporter',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestRingOldChunkImporter class >> manuallyResolvedDependencies [
	^ #(#'OpalCompiler-Core' #'FileSystem-Core' #'Collections-Strings' #'Collections-Sequenceable')
]
