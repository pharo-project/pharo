"
I hold the tests of `Zinc-HTTP`. Many of them start a server on the local machine and send it requests.
The tests of the examples are with them, in `Zinc-HTTP-Examples`, and those of HTTPS are in `Zinc-Zodiac-Tests`.
"
Class {
	#name : 'ManifestZincTests',
	#superclass : 'PackageManifest',
	#category : 'Zinc-Tests-Manifest',
	#package : 'Zinc-Tests',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestZincTests class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'System-Benchmark')
]
