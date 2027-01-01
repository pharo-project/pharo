"
I hold the tests of `System-Utilities`.
"
Class {
	#name : 'ManifestSystemUtilitiesTests',
	#superclass : 'PackageManifest',
	#category : 'System-Utilities-Tests-Manifest',
	#package : 'System-Utilities-Tests',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestSystemUtilitiesTests class >> ruleStringConcatenationRuleV1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGMethodDefinition #(#ClipboardTest #testRecentClippingIsLIFOAndRotating #false)) #'2023-11-21T22:11:16.858693+01:00') )
]
