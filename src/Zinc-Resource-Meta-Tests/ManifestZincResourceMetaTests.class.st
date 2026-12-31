"
I hold the tests of `Zinc-Resource-Meta-Core`.
`Zinc-Tests` extends my `ZnUrlTest`.
"
Class {
	#name : 'ManifestZincResourceMetaTests',
	#superclass : 'PackageManifest',
	#category : 'Zinc-Resource-Meta-Tests-Manifest',
	#package : 'Zinc-Resource-Meta-Tests',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestZincResourceMetaTests class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Zinc-HTTP')
]
