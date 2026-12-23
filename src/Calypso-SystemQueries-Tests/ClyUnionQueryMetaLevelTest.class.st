"
I test how a union query on class scopes changes its meta level.
I only reuse the setup of my superclass: SUnit doesn't inherit tests from a concrete class.
"
Class {
	#name : 'ClyUnionQueryMetaLevelTest',
	#superclass : 'ClyUnionQueryTest',
	#category : 'Calypso-SystemQueries-Tests-Queries',
	#package : 'Calypso-SystemQueries-Tests',
	#tag : 'Queries'
}

{ #category : 'tests' }
ClyUnionQueryMetaLevelTest >> testConvertingToNewMetaLevel [

	| newQuery scopes |
	self query subqueries: {
			(ClyAllMethodGroupsQuery from: ClyClassScope of: Object in: self environment).
			(ClyAllMethodGroupsQuery from: ClySubclassScope of: Array in: self environment) }.

	newQuery := self query withMetaLevelScope: ClyInstanceSideScope.
	self assert: newQuery class equals: self queryClass.
	self
		assert: (newQuery subqueries collect: [ :each | each class ])
		equals: (self query subqueries collect: [ :each | each class ]).
	self assert: newQuery requiredResult identicalTo: self query requiredResult.
	scopes := newQuery subqueries collect: [ :each | each scope ] as: Set.
	self assert: scopes equals: {
			(ClyInstanceSideScope of: Object).
			(ClySubclassScope of: Array localScope: ClyInstanceSideScope) } asSet
]
