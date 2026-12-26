Class {
	#name : 'TestResultTest',
	#superclass : 'TestCase',
	#category : 'SUnit-Tests-Core',
	#package : 'SUnit-Tests',
	#tag : 'Core'
}

{ #category : 'tests' }
TestResultTest >> testDebugFiresOneNotification [

	| unitTestClass historyAnnouncements |
	[
		unitTestClass := SUnitTest.
		unitTestClass resetAnnouncer.
		unitTestClass resetHistory.
		historyAnnouncements := OrderedCollection new.
		unitTestClass historyAnnouncer when: TestSuiteEnded do: [ :announcement | historyAnnouncements add: announcement ] for: self.
		[ unitTestClass debug: #expectedFailureFails ]
			on: Exception
			do: [ :ex | self denyEmpty: historyAnnouncements ].

		self assert: historyAnnouncements size equals: 1 ] ensure: [
			unitTestClass historyAnnouncer unsubscribe: self.
			unitTestClass resetHistory ]
]

{ #category : 'tests' }
TestResultTest >> testForgetStatusOfFiresHistoryAnnouncement [
	"Removing a method from test history should announce TestSuiteEnded
     on the class historyAnnouncer so the class-level bubble turns grey."

	| unitTest announcements selector |
	unitTest := ClassFactoryForTestCaseTest.
	unitTest resetAnnouncer.
	unitTest resetHistory.
	unitTest suite run.
	selector := (unitTest history at: #passed) anyOne.

	announcements := OrderedCollection new.
	unitTest historyAnnouncer when: TestSuiteEnded do: [ :ann | announcements add: ann ] for: self.
	unitTest forgetStatusOf: selector.
	self deny: ((unitTest history at: #passed) includes: selector).
	self assert: announcements size equals: 1.
	self assert: (announcements first isKindOf: TestSuiteEnded).
	unitTest historyAnnouncer unsubscribe: self.
	unitTest resetHistory
]

{ #category : 'tests' }
TestResultTest >> testMergeWithKeepsTheErrorsAndPasses [

	| result |
	result := TestResult new.
	result
		mergeWith: (SUnitTest selector: #error) run;
		mergeWith: (SUnitTest selector: #noop) run.
	self assert: result runCount equals: 2.
	self assert: result errorCount equals: 1.
	self assert: result passedCount equals: 1.
	self assert: result expectedDefectCount equals: 0
]

{ #category : 'tests' }
TestResultTest >> testMergeWithKeepsTheExpectedErrors [
	"A test that raises an error as expected is not an error, also after merging its result"

	| result |
	result := TestResult new.
	result mergeWith: (SUnitTest selector: #expectedErrorFails) run.
	self assert: result hasPassed.
	self assert: result errorCount equals: 0.
	self assert: result unexpectedPassCount equals: 0.
	self assert: result expectedDefectCount equals: 1
]

{ #category : 'tests' }
TestResultTest >> testMergeWithKeepsTheExpectedFailures [
	"A test that fails as expected is not a failure, also after merging its result"

	| result |
	result := TestResult new.
	result mergeWith: (SUnitTest selector: #expectedFailureFails) run.
	self assert: result hasPassed.
	self assert: result expectedDefectCount equals: 1
]

{ #category : 'tests' }
TestResultTest >> testMergeWithKeepsTheUnexpectedPasses [
	"A test that passes but was expected to fail is a failure, also after merging its result"

	| result |
	result := TestResult new.
	result mergeWith: (SUnitTest selector: #expectedFailurePasses) run.
	self assert: result failureCount equals: 1.
	self assert: result unexpectedPassCount equals: 1
]
