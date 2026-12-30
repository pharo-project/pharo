Class {
	#name : 'ReInlineTemporaryParametrizedTest',
	#superclass : 'RBAbstractRefactoringTest',
	#category : 'Refactoring-Transformations-Tests-Parametrized',
	#package : 'Refactoring-Transformations-Tests',
	#tag : 'Parametrized'
}

{ #category : 'building suites' }
ReInlineTemporaryParametrizedTest class >> testParameters [
	^ ParametrizedTestMatrix new
		addCase: { #rbClass -> ReInlineTemporaryRefactoring };
		yourself
]

{ #category : 'accessing' }
ReInlineTemporaryParametrizedTest >> constructor [
	^ #inline:from:in:
]

{ #category : 'tests - failures' }
ReInlineTemporaryParametrizedTest >> testFailureInlineTemporaryBadInterval [

	self shouldFail: (self createRefactoringWithArguments: {
				 (29 to: 100).
				 #moveDefinition.
				 RBClassDataForRefactoringTest })
]

{ #category : 'tests - failures' }
ReInlineTemporaryParametrizedTest >> testFailureInlineTemporaryMultipleRead [

	self shouldFail: (self createRefactoringWithArguments: {
				 (38 to: 62).
				 #inlineFoo:.
				 RBClassDataForRefactoringTest })
]

{ #category : 'tests - failures' }
ReInlineTemporaryParametrizedTest >> testFailureInlineTemporaryMutlipleAssignment [

	self shouldFail: (self createRefactoringWithArguments: {
				 (58 to: 81).
				 #moveDefinition.
				 RBClassDataForRefactoringTest })
]

{ #category : 'tests - failures' }
ReInlineTemporaryParametrizedTest >> testFailureInlineTemporaryReadBeforeWritten [

	self shouldFail: (self createRefactoringWithArguments: {
				 (48 to: 56).
				 #inlineTemporary.
				 RBClassDataForRefactoringTest })
]

{ #category : 'tests - failures' }
ReInlineTemporaryParametrizedTest >> testFailureInlineTemporaryVariableReassignedBeforeRead [

	| class source start refactoring |
	source := 'nextCount: aNumber | count old | count := aNumber. old := count. count := count + 1. ^ old'.
	class := model classNamed: #RBClassDataForRefactoringTest.
	class compile: source classified: #( #accessing ).
	start := source findString: 'old := count'.
	refactoring := self createRefactoringWithArguments: { (start to: start + 11). #nextCount:. class }.
	refactoring model: model.

	self shouldFail: refactoring
]

{ #category : 'tests' }
ReInlineTemporaryParametrizedTest >> testInlineTemporary [
	| refactoring |
	refactoring := self createRefactoringWithArguments:
		{ (24 to: 72) . #inlineMethod . RBClassDataForRefactoringTest }.

	self executeRefactoring: refactoring.

	self assert: ((refactoring model classNamed: #RBClassDataForRefactoringTest) parseTreeForSelector: #inlineMethod) equals: (self parseMethod: 'inlineMethod
										^self
													foo;
													inlineMethod;
													bar')
]
