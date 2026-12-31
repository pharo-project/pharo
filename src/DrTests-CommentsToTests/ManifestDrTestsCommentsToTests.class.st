"
I hold the plugin of `DrTests` that runs the examples written in comments, such as `1 + 2 >>> 3`, and reports the ones that answer another value.
"
Class {
	#name : 'ManifestDrTestsCommentsToTests',
	#superclass : 'PackageManifest',
	#category : 'DrTests-CommentsToTests-Manifest',
	#package : 'DrTests-CommentsToTests',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestDrTestsCommentsToTests class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'SUnit-UI')
]
