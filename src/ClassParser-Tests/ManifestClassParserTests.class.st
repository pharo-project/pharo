"
I hold the tests of `ClassParser`.
`OCClassBuilderTest` also builds the classes from the parsed definitions, with `Shift-ClassBuilder`.
"
Class {
	#name : 'ManifestClassParserTests',
	#superclass : 'PackageManifest',
	#category : 'ClassParser-Tests-Manifest',
	#package : 'ClassParser-Tests',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestClassParserTests class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#UndefinedClasses)
]
