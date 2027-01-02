"
I hold no test despite my name, but classes with bad code on purpose, that the tests of the quality rules check.
`RBSmalllintTestObject` has the methods with a defect. The other subclasses of `RBSmalllintTestSuperclassObject` have a defect as a class, or show the correct code.

*Used by*: `General-Rules-Tests` and `Refactoring-Environment-Tests`. `ReleaseTests` ignores my defects by name, so update it when you add some.
"
Class {
	#name : 'ManifestRefactoringCriticsTests',
	#superclass : 'PackageManifest',
	#category : 'Refactoring-Critics-Tests-Manifest',
	#package : 'Refactoring-Critics-Tests',
	#tag : 'Manifest'
}

{ #category : 'deprecation' }
ManifestRefactoringCriticsTests class >> isDeprecated [ 

	^ true
]

{ #category : 'code-critics' }
ManifestRefactoringCriticsTests class >> ruleReCompactSourceCodeRuleV1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGMethodDefinition #(#RBSmalllintTestObject #multiplePeriodsTerminatingStatement #false)) #'2023-02-08T19:04:24.544321+01:00') #(#(#RGMethodDefinition #(#RBSmalllintTestObject #multiplePeriodsTerminatingAssignmentStatement #false)) #'2023-02-08T19:04:34.298399+01:00') )
]
