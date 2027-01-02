"
I hold the tests of `Renraku`: the framework and the rules on the protocols of methods.
A test that needs code to check is a subclass of `ReCodeBasedTestCase`, which creates a class and a method, and removes them at the end.
"
Class {
	#name : 'ManifestRenrakuTests',
	#superclass : 'PackageManifest',
	#category : 'Renraku-Tests-Manifest',
	#package : 'Renraku-Tests',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestRenrakuTests class >> ruleLiteralArrayContainsSuspiciousTrueFalseOrNilRuleV1FalsePositive [
	^ #(#(#(#RGMetaclassDefinition #(#'ManifestRenrakuTests class' #ManifestRenrakuTests)) #'2023-01-29T17:30:38.57322+01:00') )
]

{ #category : 'code-critics' }
ManifestRenrakuTests class >> ruleReAllMethodsRuleForTestsV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#ReClassWithManifestForTests #falsePositiveMethod #false)) #'2027-01-02T00:00:00+00:00') )
]

{ #category : 'code-critics' }
ManifestRenrakuTests class >> ruleReAllMethodsRuleForTestsV1TODO [
	^ #(#(#(#RGMethodDefinition #(#ReClassWithManifestForTests #toDoMethod #false)) #'2027-01-02T00:00:00+00:00') )
]

{ #category : 'code-critics' }
ManifestRenrakuTests class >> ruleReCompactSourceCodeRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#ReMethodSourceCleanerTest #properMethodWithFinalDot #false)) #'2023-01-29T17:28:55.55396+01:00') )
]

{ #category : 'code-critics' }
ManifestRenrakuTests class >> ruleRefersToClassRuleV1FalsePositive [
	^ #(#(#(#RGClassDefinition #(#ReMethodSourceCleanerTest)) #'2023-01-27T22:50:46.104645+01:00') )
]
