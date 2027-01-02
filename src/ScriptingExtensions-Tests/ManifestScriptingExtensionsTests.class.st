"
I hold the tests of `ScriptingExtensions`.
"
Class {
	#name : 'ManifestScriptingExtensionsTests',
	#superclass : 'PackageManifest',
	#category : 'ScriptingExtensions-Tests-Manifest',
	#package : 'ScriptingExtensions-Tests',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestScriptingExtensionsTests class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#ScriptingExtensions)
]
