Class {
	#name : 'TestAsserterTest',
	#superclass : 'TestCase',
	#category : 'SUnit-Tests-Core',
	#package : 'SUnit-Tests',
	#tag : 'Core'
}

{ #category : 'tests' }
TestAsserterTest >> testAssertCollectionHasSameElements [
	| c1 c2 |
	c1 := { 1. 2. 3 }.
	c2 := Set with: 2 with: 3 with: 1.
	self shouldnt: [ self assertCollection: c1 hasSameElements: c2 ] raise: TestFailure.

	c2 := Set with: 2 with: 3 with: 1 with: 4.
	self should: [ self assertCollection: c1 hasSameElements: c2 ] raise: TestFailure
]

{ #category : 'tests' }
TestAsserterTest >> testDenyCollectionHasSameElements [
	| c1 c2 |
	c1 := { 1. 2. 3 }.
	c2 := Set with: 2 with: 3 with: 1.
	self should: [ self denyCollection: c1 hasSameElements: c2 ] raise: TestFailure.

	c2 := Set with: 2 with: 3 with: 1 with: 4.
	self shouldnt: [ self denyCollection: c1 hasSameElements: c2 ] raise: TestFailure
]

{ #category : 'tests' }
TestAsserterTest >> testDenyCollectionIncludesAll [
	self shouldnt: [ self denyCollection: #( 1 2 3 ) includesAll: #( 2 4 ) ] raise: TestFailure.
	self
		should: [ self denyCollection: #( 1 2 3 ) includesAll: #( 2 3 ) ]
		raise: TestFailure
		withExceptionDo: [ :failure |
			self assert: failure messageText equals: '#(1 2 3) includes all elements of #(2 3)' ]
]
