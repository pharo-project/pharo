"
A ReModifiesCollectionRuleTest is a test class for testing the behavior of ReModifiesCollectionRule
"
Class {
	#name : 'ReModifiesCollectionRuleTest',
	#superclass : 'ReAbstractRuleTestCase',
	#category : 'General-Rules-Tests-Potential Bugs',
	#package : 'General-Rules-Tests',
	#tag : 'Potential Bugs'
}

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleNotViolatedWhenModifyingOtherCollection [

	self generateMethod: 'method | col other | col := #(1 2 3). other := OrderedCollection new. col do: [ :each | other add: each ]'.
	self assertEmpty: (self myCritiquesOnMethod: self class >> #method)
]

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleNotViolatedWithNestedIteration [

	self generateMethod: 'method | col | col := #(1 2 3). col do: [ :eachOuter | col do: [ :eachInner | eachOuter = eachInner ] ]'.
	self assertEmpty: (self myCritiquesOnMethod: self class >> #method)
]

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleNotViolatedWithReadAccess [

	self generateMethod: 'method | col | col := #(1 2 3). col do: [ :each | col size ]'.
	self assertEmpty: (self myCritiquesOnMethod: self class >> #method)
]

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleWithAdd [

	self generateMethod: 'method | col | col := OrderedCollection with: 1. col do: [ :each | col add: each ]'.
	self assert: (self myCritiquesOnMethod: self class >> #method) size equals: 1
]

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleWithCascadeModification [

	self generateMethod: 'method | col | col := OrderedCollection with: 1. col do: [ :each | col size; remove: each ]'.
	self assert: (self myCritiquesOnMethod: self class >> #method) size equals: 1
]

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleWithRemove [

	self generateMethod: 'method | col | col := OrderedCollection with: 1. col do: [ :each | col remove: each ]'.
	self assert: (self myCritiquesOnMethod: self class >> #method) size equals: 1
]

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleWithRemoveKey [

	self generateMethod: 'method | dict | dict := Dictionary new. dict do: [ :each | dict removeKey: each ]'.
	self assert: (self myCritiquesOnMethod: self class >> #method) size equals: 1
]
