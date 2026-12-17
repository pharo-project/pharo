"
I take my test methods from ClyParametrizedMockTest instead of from the list of a browser.
"
Class {
	#name : 'ClyRunAllTestsFromMethodDataSourceCommandStub',
	#superclass : 'ClyRunAllTestsFromMethodDataSourceCommand',
	#category : 'Calypso-SystemPlugins-SUnit-Queries-Tests',
	#package : 'Calypso-SystemPlugins-SUnit-Queries-Tests'
}

{ #category : 'execution' }
ClyRunAllTestsFromMethodDataSourceCommandStub >> testMethodsDo: aBlock [

	aBlock value: ClyParametrizedMockTest >> #testNumberIsSet
]
