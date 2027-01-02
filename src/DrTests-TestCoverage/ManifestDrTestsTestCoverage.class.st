"
I hold the plugin of `DrTests` that shows which methods of the selected packages are run by their tests, and which statements of a method are not covered.
I subclass the collector and the result of `Coverage`, which does the measure.
"
Class {
	#name : 'ManifestDrTestsTestCoverage',
	#superclass : 'PackageManifest',
	#category : 'DrTests-TestCoverage-Manifest',
	#package : 'DrTests-TestCoverage',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestDrTestsTestCoverage class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'System-Localization')
]
