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
	"Only the first case failed, but the method failed, so all its cases run again"

	| firstCase suite |
	firstCase := (ClyParametrizedMockTest suiteForSelector: #testNumberIsSet) tests first.
	ClyParametrizedMockTest recordStatus: #failures of: firstCase.

	suite := ClyRunFailedTestsFromMethodDataSourceCommandStub new buildTestSuite.
	self assert: suite tests size equals: 2
]
