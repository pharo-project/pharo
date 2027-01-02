"
I let the user run and debug tests from the browsers of Calypso, on a selection of packages, classes or methods, and go from a class or a method to its test.
When a class has no test yet, I can generate its test class.

## Entry points

- `ClyTestCommand` is the superclass of the commands that run tests.
- `ClyTestSetUpEditorToolMorph` is the tab that edits the method `setUp` of a test class.

## Interactions with other packages

*Depends on*:
- `Calypso-SystemPlugins-SUnit-Queries`, for the results of the tests and the link between a class and its test.
- `SUnit-Core`, to run the tests.
- `DebugPoints`, to stop at the start of the test to debug.
"
Class {
	#name : 'ManifestCalypsoSystemPluginsSUnitBrowser',
	#superclass : 'PackageManifest',
	#category : 'Calypso-SystemPlugins-SUnit-Browser-Manifest',
	#package : 'Calypso-SystemPlugins-SUnit-Browser',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestCalypsoSystemPluginsSUnitBrowser class >> ruleRBTempsReadBeforeWrittenRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#TClyGenerateTestClass #testClassFor: #false)) #'2018-11-12T15:00:23.227476+01:00') )
]
