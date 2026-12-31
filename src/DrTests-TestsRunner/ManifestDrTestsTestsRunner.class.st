"
I hold the main plugin of `DrTests`: it runs the selected tests, shows them by result, and lets the user debug a failure or run some of them again.
`TestRunner-Core` runs the tests.
"
Class {
	#name : 'ManifestDrTestsTestsRunner',
	#superclass : 'PackageManifest',
	#category : 'DrTests-TestsRunner-Manifest',
	#package : 'DrTests-TestsRunner',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestDrTestsTestsRunner class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'System-Localization' #'SUnit-UI')
]
