"
I hold the code on which the tests of the refactorings work: small hierarchies, traits, shared pools and methods written to be renamed, moved or extracted.
My code does not always make sense, on purpose. Do not clean it, and do not refer to it from other code: the tests check who uses my classes.
Some of my classes have a name that ends with `Test` but are data, such as `RBTestAsDataForExtractSetupTransformationTest`.

*Used by*: `Refactoring-Core-Tests`, `Refactoring-Transformations-Tests`, `Refactoring-UI-Tests` and `NewTools-Refactoring-Commands-Tests`.
"
Class {
	#name : 'ManifestRefactoringDataForTesting',
	#superclass : 'PackageManifest',
	#category : 'Refactoring-DataForTesting-Manifest',
	#package : 'Refactoring-DataForTesting',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestRefactoringDataForTesting class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Transcript-NonInteractive')
]

{ #category : 'code-critics' }
ManifestRefactoringDataForTesting class >> ruleEquivalentSuperclassMethodsRuleV1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGClassDefinition #(#MyClassBetaSub)) #'2025-01-28T16:34:02.039066+01:00') )
]

{ #category : 'code-critics' }
ManifestRefactoringDataForTesting class >> ruleNoUnusedInstanceVariableRuleV1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGClassDefinition #(#ReClassForGeneratingEqualAndHash)) #'2024-07-05T12:05:01.988597+02:00') #(#(#RGClassDefinition #(#ReClassForGeneratingEqualAndHashExistingImplementors)) #'2024-07-05T12:07:30.662537+02:00') )
]

{ #category : 'code-critics' }
ManifestRefactoringDataForTesting class >> ruleReIvarNeitherReadNorWrittenRuleV1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGClassDefinition #(#ReClassForGeneratingPrintOn)) #'2024-06-20T19:43:13.245998+02:00') #(#(#RGClassDefinition #(#ReClassForGeneratingEqualAndHashExistingImplementors)) #'2024-06-20T19:43:13.245838+02:00') #(#(#RGClassDefinition #(#ReClassForGeneratingEqualAndHash)) #'2024-06-20T19:43:13.245672+02:00') )
]
