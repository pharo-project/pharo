Class {
	#name : 'ClyRunTestsFromMethodDataSourceCommandTest',
	#superclass : 'TestCase',
	#category : 'Calypso-SystemPlugins-SUnit-Queries-Tests',
	#package : 'Calypso-SystemPlugins-SUnit-Queries-Tests'
}

{ #category : 'running' }
ClyRunTestsFromMethodDataSourceCommandTest >> tearDown [

	ClyParametrizedMockTest resetHistory.
	super tearDown
]

{ #category : 'tests' }
ClyRunTestsFromMethodDataSourceCommandTest >> testRunAllHasEveryCaseOfAParametrizedTest [

	self assert: ClyRunAllTestsFromMethodDataSourceCommandStub new buildTestSuite tests size equals: 2
]

{ #category : 'tests' }
ClyRunTestsFromMethodDataSourceCommandTest >> testRunFailedHasEveryCaseOfAParametrizedTest [

	ClyParametrizedMockTest
		recordStatus: #failures
		of: (ClyParametrizedMockTest suiteForSelector: #testNumberIsSet) tests first.
	self assert: ClyRunFailedTestsFromMethodDataSourceCommandStub new buildTestSuite tests size equals: 2
]
