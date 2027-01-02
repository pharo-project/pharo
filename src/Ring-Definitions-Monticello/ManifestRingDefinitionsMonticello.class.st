"
I convert the definitions of Monticello, such as `MCMethodDefinition`, into the old Ring model, with `asRingDefinition`.
I am deprecated like `Ring-Definitions-Core`, which holds this model. For the present model, use `Ring-Monticello`.
"
Class {
	#name : 'ManifestRingDefinitionsMonticello',
	#superclass : 'PackageManifest',
	#category : 'Ring-Definitions-Monticello-Manifest',
	#package : 'Ring-Definitions-Monticello',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestRingDefinitionsMonticello class >> manuallyResolvedDependencies [
	^ #(#'Collections-Streams' #'Collections-Abstract')
]
