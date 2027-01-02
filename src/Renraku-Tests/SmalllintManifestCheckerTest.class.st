"
I test how ReSmalllintChecker uses the manifest of the package it checks.
"
Class {
	#name : 'SmalllintManifestCheckerTest',
	#superclass : 'ReCodeBasedTestCase',
	#instVars : [
		'checker',
		'otherMethod'
	],
	#category : 'Renraku-Tests-Rules',
	#package : 'Renraku-Tests',
	#tag : 'Rules'
}

{ #category : 'running' }
SmalllintManifestCheckerTest >> setUp [

	super setUp.
	otherMethod := testClass2 >> (testClass2 compile: 'otherMethod ^ self').

	(TheManifestBuilder of: testClass)
		installFalsePositiveOf: ScreamerRule uniqueIdentifierName version: 1;
		addFalsePositive: testMethod of: ScreamerRule uniqueIdentifierName version: 1;
		installToDoOf: ScreamerRule uniqueIdentifierName version: 1;
		addAllToDo: {
				testClass.
				otherMethod }
		of: ScreamerRule uniqueIdentifierName version: 1.

	checker := ReSmalllintChecker new.
	checker
		rule: { ScreamerRule new };
		environment: (RBClassEnvironment class: testClass);
		run
]

{ #category : 'tests' }
SmalllintManifestCheckerTest >> testCriticsOf [

	| critiques |
	critiques := checker criticsOf: ScreamerRule new.
	self assert: critiques size equals: 3.
	self assert: (critiques anySatisfy: [ :each | each sourceAnchor entity = testClass ]).
	self assert: (critiques anySatisfy: [ :each | each sourceAnchor entity = testMethod ])
]

{ #category : 'tests' }
SmalllintManifestCheckerTest >> testIsFalsePositive [

	self assert: (checker isFalsePositive: testMethod forRuleId: ScreamerRule uniqueIdentifierName versionId: 1).
	self deny: (checker isFalsePositive: otherMethod forRuleId: ScreamerRule uniqueIdentifierName versionId: 1)
]

{ #category : 'tests' }
SmalllintManifestCheckerTest >> testIsToDo [

	self assert: (checker isToDo: otherMethod forRuleId: ScreamerRule uniqueIdentifierName versionId: 1).
	self deny: (checker isToDo: testMethod forRuleId: ScreamerRule uniqueIdentifierName versionId: 1)
]

{ #category : 'tests' }
SmalllintManifestCheckerTest >> testToDoOf [

	self assert: ((checker toDoOf: ScreamerRule new) anySatisfy: [ :each | each sourceAnchor entity = testClass ]).
	self deny: ((checker toDoOf: ScreamerRule new) anySatisfy: [ :each | each sourceAnchor entity = testMethod ])
]
