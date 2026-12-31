"
I hold the tests of `Random-Core`.
"
Class {
	#name : 'ManifestRandomTests',
	#superclass : 'PackageManifest',
	#category : 'Random-Tests-Manifest',
	#package : 'Random-Tests',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestRandomTests class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Transcript-NonInteractive')
]
