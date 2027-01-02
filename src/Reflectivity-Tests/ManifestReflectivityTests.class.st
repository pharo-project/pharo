"
I hold the tests of `Reflectivity`.
They install links on my own classes, such as `ReflectivityExamples`, and remove them after each test.
"
Class {
	#name : 'ManifestReflectivityTests',
	#superclass : 'PackageManifest',
	#category : 'Reflectivity-Tests-Manifest',
	#package : 'Reflectivity-Tests',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestReflectivityTests class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Transcript-NonInteractive')
]
