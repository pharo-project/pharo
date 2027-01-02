"
I hold the tests of `Zinc-Character-Encoding-Core`.
"
Class {
	#name : 'ManifestZincCharacterEncodingTests',
	#superclass : 'PackageManifest',
	#category : 'Zinc-Character-Encoding-Tests-Manifest',
	#package : 'Zinc-Character-Encoding-Tests',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestZincCharacterEncodingTests class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'System-Benchmark' #'Random-Core' #'FileSystem-Core' #'Zinc-HTTP')
]
