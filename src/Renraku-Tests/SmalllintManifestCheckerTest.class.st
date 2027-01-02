"
I test how ReSmalllintChecker uses the manifest of the package it checks.
"
Class {
	#name : 'SmalllintManifestCheckerTest',
	#superclass : 'TestCase',
	#instVars : [
		'checker'
	],
	#category : 'Renraku-Tests-Rules',
	#package : 'Renraku-Tests',
	#tag : 'Rules'
}

{ #category : 'running' }
SmalllintManifestCheckerTest >> setUp [

	super setUp.
	checker := ReSmalllintChecker new.
	checker
		rule: { ReAllMethodsRuleForTests new };
		environment: (RBClassEnvironment class: ReClassWithManifestForTests);
		run
]

{ #category : 'tests' }
SmalllintManifestCheckerTest >> testCriticsOf [

	| critiques |
	critiques := checker criticsOf: ReAllMethodsRuleForTests new.
	self assert: critiques size equals: 3.
	self assert: (critiques anySatisfy: [ :each | each sourceAnchor entity = (ReClassWithManifestForTests >> #falsePositiveMethod) ]).
	self assert: (critiques anySatisfy: [ :each | each sourceAnchor entity = (ReClassWithManifestForTests >> #toDoMethod) ])
]

{ #category : 'tests' }
SmalllintManifestCheckerTest >> testIsFalsePositive [

	| ruleId |
	ruleId := ReAllMethodsRuleForTests uniqueIdentifierName.
	self assert: (checker isFalsePositive: ReClassWithManifestForTests >> #falsePositiveMethod forRuleId: ruleId versionId: 1).
	self deny: (checker isFalsePositive: ReClassWithManifestForTests >> #unknownMethod forRuleId: ruleId versionId: 1)
]

{ #category : 'tests' }
SmalllintManifestCheckerTest >> testIsToDo [

	| ruleId |
	ruleId := ReAllMethodsRuleForTests uniqueIdentifierName.
	self assert: (checker isToDo: ReClassWithManifestForTests >> #toDoMethod forRuleId: ruleId versionId: 1).
	self deny: (checker isToDo: ReClassWithManifestForTests >> #unknownMethod forRuleId: ruleId versionId: 1)
]

{ #category : 'tests' }
SmalllintManifestCheckerTest >> testToDoOf [

	| toDos |
	toDos := checker toDoOf: ReAllMethodsRuleForTests new.
	self assert: (toDos anySatisfy: [ :each | each sourceAnchor entity = (ReClassWithManifestForTests >> #toDoMethod) ]).
	self deny: (toDos anySatisfy: [ :each | each sourceAnchor entity = (ReClassWithManifestForTests >> #unknownMethod) ])
]
