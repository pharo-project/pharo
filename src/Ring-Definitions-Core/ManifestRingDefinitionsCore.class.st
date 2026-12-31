"
I hold the first model of Pharo code, where each class or method is described by an object such as `RGClassDefinition` or `RGMethodDefinition`. `asRingDefinition`, sent to a class or a method, answers its description.
I am deprecated: use `Ring-Core` in new code.

## Interactions with other packages

*Used by*: `Epicea`, which describes the code of its logs with me, `Monticello-Model`, `Manifest-Core`, `Ring-OldChunkImporter`, `Ring-Definitions-Monticello` and `NewTools-MethodBrowsers`. I cannot be removed before they change.
"
Class {
	#name : 'ManifestRingDefinitionsCore',
	#superclass : 'PackageManifest',
	#category : 'Ring-Definitions-Core-Manifest',
	#package : 'Ring-Definitions-Core',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestRingDefinitionsCore class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'SUnit-Core' #'Collections-Abstract')
]
