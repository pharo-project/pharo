"
I test that ""Run test"" runs all the tests first, and then proposes the failing ones, instead of opening one debugger for each failure. ClyRunTestsFromMethodsCommandTest tests the code that it shares with the test icon.
"
Class {
	#name : 'SycRunTestCommandTest',
	#superclass : 'TestCase',
	#category : 'SystemCommands-MethodCommands-Tests-Tests',
	#package : 'SystemCommands-MethodCommands-Tests',
	#tag : 'Tests'
}

{ #category : 'running' }
SycRunTestCommandTest >> tearDown [

	SycFirstMockTest resetHistory.
	SycSecondMockTest resetHistory.
	super tearDown
]

{ #category : 'tests' }
SycRunTestCommandTest >> testRunsEveryCaseInEverySubclassBeforeProposingTheFailingOnes [
	"The test has two cases and its abstract class has two subclasses: it runs four times, and always fails. There is one notification and one list for all of them."

	| command |
	command := SycRunTestCommandStub new.
	command method: SycAbstractMockTest >> #alwaysFails.
	command executeRefactoring.

	self assert: command notifiedResults size equals: 1.
	self assert: command notifiedResults first runCount equals: 4.
	self assert: command proposedCases size equals: 4
]
