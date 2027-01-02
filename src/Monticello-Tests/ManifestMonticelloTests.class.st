"
I hold the tests of `Monticello` and of the packages around it, such as `Monticello-Model`, `MonticelloFileServices` and `MonticelloRemoteRepositories`.
They change, unload and load again the classes of `MonticelloMocks`: do not use these for anything else.
`MCSmalltalkhubRepositoryTest` needs the network.
"
Class {
	#name : 'ManifestMonticelloTests',
	#superclass : 'PackageManifest',
	#category : 'Monticello-Tests-Manifest',
	#package : 'Monticello-Tests',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestMonticelloTests class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Zinc-Resource-Meta-Core')
]
