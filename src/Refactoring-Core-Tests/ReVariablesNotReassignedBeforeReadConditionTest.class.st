"
A ReVariablesNotReassignedBeforeReadConditionTest is a test class for testing the behavior of ReVariablesNotReassignedBeforeReadCondition
"
Class {
	#name : 'ReVariablesNotReassignedBeforeReadConditionTest',
	#superclass : 'RBAbstractConditionTest',
	#category : 'Refactoring-Core-Tests-Conditions',
	#package : 'Refactoring-Core-Tests',
	#tag : 'Conditions'
}

{ #category : 'helpers' }
ReVariablesNotReassignedBeforeReadConditionTest >> conditionFor: aString [
	"Answer the condition to inline the temporary named old in the statements of aString"

	| tree |
	tree := OCParser parseMethod: 'method ' , aString.
	^ ReVariablesNotReassignedBeforeReadCondition new
		  assignmentNode: (tree assignmentNodes detect: [ :each | each variable name = 'old' ]);
		  definingNode: tree;
		  yourself
]

{ #category : 'tests' }
ReVariablesNotReassignedBeforeReadConditionTest >> testLoopReassignsVariableAfterRead [
	"The second iteration would use the new value of foo"

	self deny: (self conditionFor: '| old | old := foo. [ foo > 9 ] whileFalse: [ self use: old. foo := foo + 1 ]') check
]

{ #category : 'tests' }
ReVariablesNotReassignedBeforeReadConditionTest >> testReadInBlockEvaluatedLater [

	self deny: (self conditionFor: '| old block | old := foo. block := [ old ]. foo := 0. ^ block value') check
]

{ #category : 'tests' }
ReVariablesNotReassignedBeforeReadConditionTest >> testReadInConditionalBranch [

	self assert: (self conditionFor: '| old | old := foo. self isReady ifTrue: [ self use: old ]. foo := 0') check
]

{ #category : 'tests' }
ReVariablesNotReassignedBeforeReadConditionTest >> testUnrelatedVariableReassigned [

	self assert: (self conditionFor: '| old | old := foo. bar := 0. ^ old') check
]

{ #category : 'tests' }
ReVariablesNotReassignedBeforeReadConditionTest >> testVariableAssignedFromTemporary [
	"old is read before foo changes"

	self assert: (self conditionFor: '| old | old := foo. foo := old + 1') check
]

{ #category : 'tests' }
ReVariablesNotReassignedBeforeReadConditionTest >> testVariableNotReassigned [

	self assert: (self conditionFor: '| old | old := foo + 1. self doSomething. ^ old') check
]

{ #category : 'tests' }
ReVariablesNotReassignedBeforeReadConditionTest >> testVariableReassignedAfterRead [

	self assert: (self conditionFor: '| old | old := foo. self use: old. foo := 0') check
]

{ #category : 'tests' }
ReVariablesNotReassignedBeforeReadConditionTest >> testVariableReassignedBeforeRead [

	self deny: (self conditionFor: '| old | old := foo. foo := 0. ^ old') check
]

{ #category : 'tests' }
ReVariablesNotReassignedBeforeReadConditionTest >> testVariableReassignedByEnclosingAssignment [

	self deny: (self conditionFor: '| old | foo := (old := foo) + 1. ^ old') check
]

{ #category : 'tests' }
ReVariablesNotReassignedBeforeReadConditionTest >> testVariableReassignedInConditionalBranch [

	self deny: (self conditionFor: '| old | old := foo. self isReady ifTrue: [ foo := 0 ]. ^ old') check
]

{ #category : 'tests' }
ReVariablesNotReassignedBeforeReadConditionTest >> testViolationMessage [

	self
		assert: (self conditionFor: '| old | old := foo. foo := 0. ^ old') errorString
		equals: 'Cannot inline ''old'': ''foo'' is assigned before ''old'' is used.'
]
