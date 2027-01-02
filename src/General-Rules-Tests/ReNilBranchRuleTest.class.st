Class {
	#name : 'ReNilBranchRuleTest',
	#superclass : 'ReAbstractRuleTestCase',
	#category : 'General-Rules-Tests-Design Flaws',
	#package : 'General-Rules-Tests',
	#tag : 'Design Flaws'
}

{ #category : 'tests' }
ReNilBranchRuleTest >> testRuleNotViolated [

	self generateMethod: 'method 1 < 0 ifTrue: [ 1 ]'.
	self assertEmpty: (self myCritiquesOnMethod: self class >> #method)
]

{ #category : 'tests' }
ReNilBranchRuleTest >> testRuleWithAssignedValue [

	self generateMethod: 'method | y | y := 1 < 0 ifTrue: [ 1 ] ifFalse: [ nil ]. ^ y'.
	self assert: (self myCritiquesOnMethod: self class >> #method) size equals: 1
]

{ #category : 'tests' }
ReNilBranchRuleTest >> testRuleWithIfFalse [

	self generateMethod: 'method 1 < 0 ifFalse: [ 1 ] ifTrue: [ nil ]'.
	self assert: (self myCritiquesOnMethod: self class >> #method) size equals: 1
]

{ #category : 'tests' }
ReNilBranchRuleTest >> testRuleWithIfTrue [

	self generateMethod: 'method 1 < 0 ifTrue: [ 1 ] ifFalse: [ nil ]'.
	self assert: (self myCritiquesOnMethod: self class >> #method) size equals: 1
]

{ #category : 'tests' }
ReNilBranchRuleTest >> testRuleWithReturnedIfFalse [

	self generateMethod: 'method ^ 1 < 0 ifFalse: [ 1 ] ifTrue: [ nil ]'.
	self assertEmpty: (self myCritiquesOnMethod: self class >> #method)
]

{ #category : 'tests' }
ReNilBranchRuleTest >> testRuleWithReturnedIfTrue [

	self generateMethod: 'method ^ 1 < 0 ifTrue: [ 1 ] ifFalse: [ nil ]'.
	self assertEmpty: (self myCritiquesOnMethod: self class >> #method)
]

{ #category : 'tests' }
ReNilBranchRuleTest >> testRuleWithUnusedValue [

	self generateMethod: 'method 1 < 0 ifTrue: [ 1 ] ifFalse: [ nil ]. ^ 33'.
	self assert: (self myCritiquesOnMethod: self class >> #method) size equals: 1
]
