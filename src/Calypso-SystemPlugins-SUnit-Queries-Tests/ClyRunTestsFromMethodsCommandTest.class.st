Class {
	#name : 'ClyRunTestsFromMethodsCommandTest',
	#superclass : 'TestCase',
	#category : 'Calypso-SystemPlugins-SUnit-Queries-Tests',
	#package : 'Calypso-SystemPlugins-SUnit-Queries-Tests'
}

{ #category : 'running' }
ClyRunTestsFromMethodsCommandTest >> tearDown [

	ClyParametrizedMockTest resetHistory.
	super tearDown
]

{ #category : 'tests' }
ClyRunTestsFromMethodsCommandTest >> testKeepsTheResultsOfOtherTests [

	ClyRunTestsFromMethodsCommandStub new runTest: #testNumberIsPositive of: ClyParametrizedMockTest.
	ClyRunTestsFromMethodsCommandStub new runTest: #testNumberIsSet of: ClyParametrizedMockTest.
	self assertCollection: (ClyParametrizedMockTest history at: #passed) hasSameElements: #( #testNumberIsPositive
	   #testNumberIsSet )
]

{ #category : 'tests' }
ClyRunTestsFromMethodsCommandTest >> testRunsEveryCaseOfAParametrizedTest [

	| command |
	command := ClyRunTestsFromMethodsCommandStub new.
	command runTest: #testNumberIsSet of: ClyParametrizedMockTest.
	self assert: command notifiedResults size equals: 1.
	self assert: command notifiedResults first passedCount equals: 2
]
