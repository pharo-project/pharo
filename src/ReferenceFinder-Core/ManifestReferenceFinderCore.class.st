"
I find why an object is still in memory: I search the shortest path of references from one object to another, by default from the globals of the system.

```smalltalk
ReferenceFinder findPathToInstanceOf: WriteStream
```

My test, `ReferenceFinderTest`, is in me and not in a package of its own.
"
Class {
	#name : 'ManifestReferenceFinderCore',
	#superclass : 'PackageManifest',
	#category : 'ReferenceFinder-Core-Manifest',
	#package : 'ReferenceFinder-Core',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestReferenceFinderCore class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Transcript-NonInteractive')
]

{ #category : 'code-critics' }
ManifestReferenceFinderCore class >> ruleRBBadMessageRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#ReferenceFinder #_object:instVarAt: #false)) #'2019-07-13T17:57:52.391956+02:00') )
]

{ #category : 'code-critics' }
ManifestReferenceFinderCore class >> ruleRBUtilityMethodsRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#ReferenceFinder #_object:instVarAt: #false)) #'2019-07-13T17:57:56.103956+02:00') #(#(#RGMethodDefinition #(#ReferenceFinder #_objectClass: #false)) #'2019-07-13T17:58:01.445956+02:00') #(#(#RGMethodDefinition #(#ReferenceFinder #_objectSize: #false)) #'2019-07-13T17:58:07.452956+02:00') #(#(#RGMethodDefinition #(#ReferenceFinder #_object:at: #false)) #'2019-07-13T17:58:22.138956+02:00') )
]
