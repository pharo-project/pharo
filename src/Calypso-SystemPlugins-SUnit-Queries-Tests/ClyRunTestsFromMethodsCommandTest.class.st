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
ClyRunTestsFromMethodsCommandTest >> testDebugsTheChosenCase [
	"Debugging a test does not catch its failure: this is what opens a debugger"

	| command failingCase |
	command := ClyRunTestsFromMethodsCommandStub new.
	command runTest: #numberIsOne of: ClyParametrizedMockTest.

	failingCase := command proposedCases first.
	self should: [ command chooseCase: failingCase ] raise: TestFailure
]

{ #category : 'tests' }
ClyRunTestsFromMethodsCommandTest >> testKeepsTheResultsOfOtherTests [

	ClyRunTestsFromMethodsCommandStub new runTest: #testNumberIsPositive of: ClyParametrizedMockTest.
	ClyRunTestsFromMethodsCommandStub new runTest: #testNumberIsSet of: ClyParametrizedMockTest.
	self assertCollection: (ClyParametrizedMockTest history at: #passed) hasSameElements: #( #testNumberIsPositive
	   #testNumberIsSet )
]

{ #category : 'tests' }
ClyRunTestsFromMethodsCommandTest >> testProposesTheFailingCasesAfterRunningThemAll [
	"numberIsOne has two cases: it passes when number is 1 and fails when number is 2"

	| command result |
	command := ClyRunTestsFromMethodsCommandStub new.
	command runTest: #numberIsOne of: ClyParametrizedMockTest.

	result := command notifiedResults first.
	self assert: result passedCount equals: 1.
	self assert: result failureCount equals: 1.
	self assert: command proposedCases size equals: 1.
	self assert: command proposedCases first caseIndex equals: 2
]

{ #category : 'tests' }
ClyRunTestsFromMethodsCommandTest >> testRunsEveryCaseOfAParametrizedTest [

	| command |
	command := ClyRunTestsFromMethodsCommandStub new.
	command runTest: #testNumberIsSet of: ClyParametrizedMockTest.
	self assert: command notifiedResults size equals: 1.
	self assert: command notifiedResults first passedCount equals: 2
]
