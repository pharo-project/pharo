"
I show a short notification on the world, in a corner by default, which disappears after a delay. I am inspired by the MIT Snarl of Tony Garnock-Jones.

```smalltalk
GrowlMorph openWithLabel: 'Tests' contents: 'All the tests passed'
```

*Used by*: `Spec2-Adapters-Morphic`, for the notifications of the Spec applications, and `Morphic-Desktop`.
"
Class {
	#name : 'ManifestGrowl',
	#superclass : 'PackageManifest',
	#category : 'Growl-Manifest',
	#package : 'Growl',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestGrowl class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'SUnit-UI')
]

{ #category : 'code-critics' }
ManifestGrowl class >> ruleRBBadMessageRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#GrowlMorph #activeGrowlMorphsIn: #false)) #'2018-06-27T18:15:09.571924+02:00') )
]

{ #category : 'code-critics' }
ManifestGrowl class >> ruleRBRefersToClassRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#GrowlMorph #activeGrowlMorphsIn: #false)) #'2018-06-27T18:15:02.892206+02:00') )
]
