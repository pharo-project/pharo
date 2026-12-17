Class {
	#name : 'RBSplitCascadeParametrizedTest',
	#superclass : 'RBAbstractRefactoringTest',
	#category : 'Refactoring-Transformations-Tests-SingleParametrized',
	#package : 'Refactoring-Transformations-Tests',
	#tag : 'SingleParametrized'
}

{ #category : 'building suites' }
RBSplitCascadeParametrizedTest class >> testParameters [
	^ ParametrizedTestMatrix new
		addCase: { #rbClass -> RBSplitCascadeRefactoring };
		yourself
]

{ #category : 'accessing' }
RBSplitCascadeParametrizedTest >> constructor [
	^ #split:from:in:
]

{ #category : 'data' }
RBSplitCascadeParametrizedTest >> methodWithCascades [
	| a |
	a := Object new initialize; asString.
	^ a
]

{ #category : 'tests - failures' }
RBSplitCascadeParametrizedTest >> testFailureMethodWithoutCascade [
	self shouldFail: (self createRefactoringWithArguments:
		{ (54 to: 55) . ('an', 'InstVar:') asSymbol . RBBasicLintRuleTestData })
]

{ #category : 'tests - failures' }
RBSplitCascadeParametrizedTest >> testFailureNonExistantSelectorName [
	self shouldFail: (self createRefactoringWithArguments:
		{ (54 to: 55) . #foo . self class })
]

{ #category : 'tests' }
RBSplitCascadeParametrizedTest >> testSplitCascadeRefactoring [
	| refactoring |
	refactoring := self createRefactoringWithArguments:
		{ (54 to: 55) . #methodWithCascades . self class }.

	self executeRefactoring: refactoring.

	self assert: ((refactoring model classNamed: #RBSplitCascadeParametrizedTest) parseTreeForSelector: #methodWithCascades) equals: (self parseMethod: 'methodWithCascades
	| a receiver |
	receiver := Object new.
	receiver initialize.
	a := receiver asString.
	^ a')
]
