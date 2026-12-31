"
I hold the quality rules that the tools check on any Pharo code: possible bugs, bad idioms, slow code, design flaws and style. Each class is a rule.

## Interactions with other packages

*Depends on*: `Renraku`, the framework that defines what a rule is and runs it.

*Used by*: nobody by name, except tests: `Renraku` finds the rules by looking at the subclasses of `ReAbstractRule`. `ReleaseTests` checks some of my rules on the whole image.

The rules on tests are in `SUnit-Rules`, and those on one tool or on the architecture of Pharo in `Specific-Rules`.
"
Class {
	#name : 'ManifestGeneralRules',
	#superclass : 'PackageManifest',
	#category : 'General-Rules-Manifest',
	#package : 'General-Rules',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestGeneralRules class >> ruleBadMessageRule2V1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGMethodDefinition #(#ReBaselineWithProperSuperclassRule #basicCheck: #false)) #'2024-05-13T22:11:20.009568+02:00') )
]

{ #category : 'code-critics' }
ManifestGeneralRules class >> ruleLiteralArrayCharactersRuleV1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGMethodDefinition #(#ReMethodSelectorKeywordCasingRule #basicCheck: #false)) #'2024-02-19T21:54:28.482657+01:00') )
]
