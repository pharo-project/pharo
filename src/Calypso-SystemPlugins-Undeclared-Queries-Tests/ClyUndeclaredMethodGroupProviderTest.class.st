Class {
	#name : 'ClyUndeclaredMethodGroupProviderTest',
	#superclass : 'ClyMethodGroupProviderTest',
	#category : 'Calypso-SystemPlugins-Undeclared-Queries-Tests',
	#package : 'Calypso-SystemPlugins-Undeclared-Queries-Tests'
}

{ #category : 'running' }
ClyUndeclaredMethodGroupProviderTest >> classSampleWhichHasGroup [

	^ClyClassWithUndeclares
]

{ #category : 'running' }
ClyUndeclaredMethodGroupProviderTest >> groupProviderClass [
	^ClyUndeclaredMethodGroupProvider
]

{ #category : 'running' }
ClyUndeclaredMethodGroupProviderTest >> setUp [

	super setUp.
	ClyClassWithUndeclares installMethodsWithUndeclares
]

{ #category : 'running' }
ClyUndeclaredMethodGroupProviderTest >> tearDown [

	ClyClassWithUndeclares removeMethodsWithUndeclares.
	super tearDown
]
