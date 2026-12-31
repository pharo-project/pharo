"
I hold the plugin of `DrTests` that gives the time each test takes, grouped by result or by class.
"
Class {
	#name : 'ManifestDrTestsTestsProfiling',
	#superclass : 'PackageManifest',
	#category : 'DrTests-TestsProfiling-Manifest',
	#package : 'DrTests-TestsProfiling',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestDrTestsTestsProfiling class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'System-Localization')
]
