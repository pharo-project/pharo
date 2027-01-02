Class {
	#name : 'ClyUndeclaredMethodsQueryTest',
	#superclass : 'ClyMethodQueryTest',
	#category : 'Calypso-SystemPlugins-Undeclared-Queries-Tests',
	#package : 'Calypso-SystemPlugins-Undeclared-Queries-Tests'
}

{ #category : 'running' }
ClyUndeclaredMethodsQueryTest >> createQuery [
	^ ClyUndeclaredMethodsQuery
		from: (ClyClassScope of: ClyClassWithUndeclares in: environment)
]

{ #category : 'running' }
ClyUndeclaredMethodsQueryTest >> setUp [

	super setUp.
	ClyClassWithUndeclares installMethodsWithUndeclares
]

{ #category : 'running' }
ClyUndeclaredMethodsQueryTest >> tearDown [

	ClyClassWithUndeclares removeMethodsWithUndeclares.
	super tearDown
]

{ #category : 'tests' }
ClyUndeclaredMethodsQueryTest >> testCheckIfEmpty [
	query scope: (ClyMethodScope
		of: ClyClassWithUndeclares >> #method1WithUndeclares in: environment).
	self deny: query checkEmptyResult.

	query scope: (ClyMethodScope of: Object >> #printString in: environment).
	self assert: query checkEmptyResult
]

{ #category : 'tests' }
ClyUndeclaredMethodsQueryTest >> testFromThreeMethods [

	self queryFromScope: ClyMethodScope ofAll: {
		ClyClassWithUndeclares >> #method1WithUndeclares.
		ClyClassWithUndeclares >> #method2WithUndeclares.
		Object >> #printString}.

	self assert: foundSelectors sorted asArray equals: #(method1WithUndeclares method2WithUndeclares)
]

{ #category : 'tests' }
ClyUndeclaredMethodsQueryTest >> testNotSelectsClassSideMethodWhichReturnesFloat [

	self deny: (query selectsMethod: ClyClassWithUndeclares class>>#withFloatReturn)
]

{ #category : 'tests' }
ClyUndeclaredMethodsQueryTest >> testNotSelectsMethodWhichHasNoUndeclares [

	self deny: (query selectsMethod: Object >> #printString)
]

{ #category : 'tests' }
ClyUndeclaredMethodsQueryTest >> testSelectsMethodWhichUsesUndeclares [

	self assert: (query selectsMethod: ClyClassWithUndeclares >> #method1WithUndeclares)
]
