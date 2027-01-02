"
I hold the tests of `General-Rules`. The code they check is in `Refactoring-Critics-Tests`, or compiled by the test.
`ReAbstractRuleTestCase` is the superclass of the test of a rule.
"
Class {
	#name : 'ManifestGeneralRulesTests',
	#superclass : 'PackageManifest',
	#category : 'General-Rules-Tests-Manifest',
	#package : 'General-Rules-Tests',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestGeneralRulesTests class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#ScriptingExtensions)
]

{ #category : 'code-critics' }
ManifestGeneralRulesTests class >> ruleMethodSelectorKeywordCasingRuleV1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGMethodDefinition #(#ReMethodSelectorKeywordCasingRuleTest #keyWordMethodWith:WrongCasingAtEnd: #false)) #'2024-02-19T21:57:16.289796+01:00') #(#(#RGMethodDefinition #(#ReMethodSelectorKeywordCasingRuleTest #KeyWordMethodWith:wrongCasingAtEnd: #false)) #'2024-02-19T21:57:21.447237+01:00') )
]
