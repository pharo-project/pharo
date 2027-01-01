Class {
	#name : 'RBExtractToTemporaryParametrizedTest',
	#superclass : 'RBAbstractRefactoringTest',
	#category : 'Refactoring-Transformations-Tests-Parametrized',
	#package : 'Refactoring-Transformations-Tests',
	#tag : 'Parametrized'
}

{ #category : 'building suites' }
RBExtractToTemporaryParametrizedTest class >> testParameters [
	^ ParametrizedTestMatrix new
		addCase: { #rbClass -> RBExtractToTemporaryRefactoring };
		yourself
]

{ #category : 'accessing' }
RBExtractToTemporaryParametrizedTest >> constructor [
	^ #extract:to:from:in:
]

{ #category : 'tests' }
RBExtractToTemporaryParametrizedTest >> testExtractToTemporaryForLastStatementInBlock [
	| refactoring methodName |
	methodName := #caller2.
	refactoring := self createRefactoringWithArguments:
		{ (52 to: 73) . 'temp' . methodName . RBClassDataForRefactoringTest }.
	self executeRefactoring: refactoring.

	self assert: ((refactoring model classNamed: #RBClassDataForRefactoringTest) parseTreeForSelector: methodName) equals: (self parseMethod: 'caller2
	^(1 to: 10) inject: 1 into: [:sum :each | | temp | temp := sum * (self foo: each). temp]')
]

{ #category : 'tests' }
RBExtractToTemporaryParametrizedTest >> testExtractToTemporaryInsideBlock [
	| refactoring |
	refactoring := self createRefactoringWithArguments:
		{ (130 to: 138) . 'asdf' . #noMoveDefinition . RBClassDataForRefactoringTest }.
	self executeRefactoring: refactoring.

	self assert: ((refactoring model classNamed: #RBClassDataForRefactoringTest) parseTreeForSelector: #noMoveDefinition) equals: (self parseMethod: 'noMoveDefinition
	| temp |
	^(self collect:
			[:each |
			temp := each printString.
			temp , temp])
		select: [:each | | asdf | asdf := each size. temp := asdf + temp]')
]

{ #category : 'tests' }
RBExtractToTemporaryParametrizedTest >> testExtractToTemporaryWithDuplicates [
	| refactoring |
	refactoring := self createRefactoringWithArguments:
		{ (73 to: 77) . 'temp' . #demoMethodWithDuplicates . RBClassDataForRefactoringTest }.
	self executeRefactoring: refactoring.
	self assert: ((refactoring model classNamed: #RBClassDataForRefactoringTest) parseTreeForSelector: #demoMethodWithDuplicates) equals: (self parseMethod: 'demoMethodWithDuplicates
	| a b result1 result2 answer temp |
	a := 3.
	temp := a + 5.
	b := temp.
	result1 := a + b.
	result2 := temp.
	answer := result1 + result2 + temp.
	^ answer')
]

{ #category : 'tests' }
RBExtractToTemporaryParametrizedTest >> testExtractToTemporaryWithDuplicatesInEarlierNestedScopes [
	| refactoring |
	refactoring := self createRefactoringWithArguments:
		{ (130 to: 145) . 'someValue' . #demoMethodWithDuplicatesInEarlierBlocks . RBClassDataForRefactoringTest }.
	self executeRefactoring: refactoring.
	self assert: ((refactoring model classNamed: #RBClassDataForRefactoringTest) parseTreeForSelector: #demoMethodWithDuplicatesInEarlierBlocks) equals: (self parseMethod: 'demoMethodWithDuplicatesInEarlierBlocks
	|someValue|
	someValue := self someMethod.
	(3 to: 10) do: [ :i |
		someValue \\ i = 0 ifTrue: [ self performAction: i ] ].
	someValue odd ifTrue: [ self performAction ]')
]

{ #category : 'tests' }
RBExtractToTemporaryParametrizedTest >> testExtractToTemporaryWithDuplicatesInOtherScopes [
	| refactoring |
	refactoring := self createRefactoringWithArguments:
		{ (58 to: 64) . 'j' . #demoMethodWithDuplicatesInBlocks . RBClassDataForRefactoringTest }.
	self executeRefactoring: refactoring.
	self assert: ((refactoring model classNamed: #RBClassDataForRefactoringTest) parseTreeForSelector: #demoMethodWithDuplicatesInBlocks) equals: (self parseMethod: 'demoMethodWithDuplicatesInBlocks

	(1 to: 10) do: [ :i |
		| j |
		j := i + 1.
		j odd ifTrue: [ j doSomething ] ].
	(1 to: 10) do: [ :i |
		(i + 1) even ifTrue: [ (i + 1) doSomethingElse ] ]')
]

{ #category : 'tests - failures' }
RBExtractToTemporaryParametrizedTest >> testFailureBadInterval [
	self shouldFail:
		(self createRefactoringWithArguments:
			{ (24 to: 30) . 'asdf' . #testMethod . RBClassDataForRefactoringTest }).
	self shouldFail:
		(self createRefactoringWithArguments:
			{ (14 to: 105) . 'asdf' . #testMethod1 . RBClassDataForRefactoringTest }).
	self shouldFail:
		(self createRefactoringWithArguments:
			{ (61 to: 101) . 'asdf' . #noMoveDefinition . RBClassDataForRefactoringTest })
]

{ #category : 'tests - failures' }
RBExtractToTemporaryParametrizedTest >> testFailureBadName [
	self shouldFail:
		(self createRefactoringWithArguments:
			{ (14 to: 23) . 'a sdf' . #testMethod . RBClassDataForRefactoringTest })
]

{ #category : 'tests - failures' }
RBExtractToTemporaryParametrizedTest >> testFailureNoValidNameOfTemp [

	self shouldFail: (self createRefactoringWithArguments: {
				 (51 to: 60).
				 'collection'.
				 #modifiesCollection.
				 RBClassDataForRefactoringTest })
]

{ #category : 'tests - failures' }
RBExtractToTemporaryParametrizedTest >> testFailureNonExistantSelector [
	self shouldFail:
		( self createRefactoringWithArguments:
			{ (14 to: 23) . 'asdf' . #checkClass1: . RBClassDataForRefactoringTest })
]

{ #category : 'tests' }
RBExtractToTemporaryParametrizedTest >> testWarningExistingInstanceVariable [

	self shouldWarn: (self createRefactoringWithArguments: {
				 (20 to: 24).
				 'instanceVariable'.
				 #justExpression .
				 RBClassDataForRefactoringTest })
]
