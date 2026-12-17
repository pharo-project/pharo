"
I take my test methods from ClyParametrizedMockTest instead of from the list of a browser.
"
Class {
	#name : 'ClyRunFailedTestsFromMethodDataSourceCommandStub',
	#superclass : 'ClyRunFailedTestsFromMethodDataSourceCommand',
	#category : 'Calypso-SystemPlugins-SUnit-Queries-Tests',
	#package : 'Calypso-SystemPlugins-SUnit-Queries-Tests'
}

{ #category : 'execution' }
ClyRunFailedTestsFromMethodDataSourceCommandStub >> testMethodsDo: aBlock [

	aBlock value: ClyParametrizedMockTest >> #testNumberIsSet
]
