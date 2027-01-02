"
I hold test classes that pass, fail or signal an error on purpose, such as `GreenTest`, `RedTest` and `YellowTest`. The tests of `TestRunner-Tests` run them and count the results: do not change them.
They are ignored in a normal run of the tests.
"
Class {
	#name : 'ManifestTestRunnerFakeTests',
	#superclass : 'PackageManifest',
	#category : 'TestRunner-FakeTests-Manifest',
	#package : 'TestRunner-FakeTests',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestTestRunnerFakeTests class >> ruleReTestClassNameShouldEndWithTestRuleV1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGPackageDefinition #(#'TestRunner-FakeTests')) #'2026-03-12T08:30:13.747425-03:00') )
]

{ #category : 'code-critics' }
ManifestTestRunnerFakeTests class >> ruleReTestClassNotInPackageWithTestEndingNameRuleV1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGPackageDefinition #(#'TestRunner-FakeTests')) #'2026-03-12T08:28:56.081057-03:00') )
]
