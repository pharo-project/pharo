"
I hold the tests of `System-Benchmark`.
"
Class {
	#name : 'ManifestSystemBenchmarkTests',
	#superclass : 'PackageManifest',
	#category : 'System-Benchmark-Tests-Manifest',
	#package : 'System-Benchmark-Tests',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestSystemBenchmarkTests class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'System-Time' #'Math-Operations-Extensions')
]
