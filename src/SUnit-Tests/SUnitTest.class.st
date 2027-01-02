"
This is both an example of writing tests and a self test for the SUnit. The tests 
here are pretty strange, since you want to make sure things blow up. You should 
not generally have to write tests this complicated in structure, although they 
will be far more complicated in terms of your own objects- more assertions, more 
complicated setup. Kent says: ""Never forget, however, that if the tests are hard 
to write, something is probably wrong with the design"".
"
Class {
	#name : 'SUnitTest',
	#superclass : 'TestCase',
	#instVars : [
		'hasRun',
		'hasSetup',
		'hasRanOnce',
		'forkedProcesses'
	],
	#category : 'SUnit-Tests-Core',
	#package : 'SUnit-Tests',
	#tag : 'Core'
}

{ #category : 'history' }
SUnitTest class >> lastStoredRun [
	^ ((Dictionary new) add: (#passed->((Set new) add: #testWithExceptionDo; add: #testAssert; add: #testRanOnlyOnce; add: #testDialectLocalizedException; add: #testFail; add: #testDefects; add: #testIsNotRerunOnDebug; add: #testResult; add: #testRunning; add: #testError; add: #testException; add: #testShould; add: #testSuite; yourself)); add: (#timeStamp->'22 November 2008 10:11:35 pm'); add: (#failures->((Set new))); add: (#errors->((Set new))); yourself)
]

{ #category : 'private' }
SUnitTest >> assertForTestResult: aResult runCount: aRunCount passed: aPassedCount failed: aFailureCount errors: anErrorCount [

	self assert: aResult runCount equals: aRunCount.
	self assert: aResult passedCount equals: aPassedCount.
	self assert: aResult failureCount equals: aFailureCount.
	self assert: aResult errorCount equals: anErrorCount
]

{ #category : 'private' }
SUnitTest >> assertForTestResult: aResult runCount: aRunCount passed: aPassedCount failed: aFailureCount errors: anErrorCount expectedFailures: anExpectedFailureCount [
	self assert: aResult runCount equals: aRunCount.
	self assert: aResult expectedPassCount equals: aPassedCount.
	self assert: aResult failureCount equals: aFailureCount.
	self assert: aResult errorCount equals: anErrorCount.
	self assert: aResult expectedDefectCount equals: anExpectedFailureCount
]

{ #category : 'helpers' }
SUnitTest >> assertTerminationOfFailedChildProcesses [

	| failedProcesses |
	failedProcesses := self failedChildProcesses.
	self assert: failedProcesses isNotEmpty.
	self assert: (failedProcesses allSatisfy: #isTerminated)
]

{ #category : 'helpers' }
SUnitTest >> deprecatedMessage [
	self deprecated: 'Deprecated method used by #testIgnoreDeprecationWarnings' on: '' in: ''
]

{ #category : 'private' }
SUnitTest >> error [
	<ignoreNotImplementedSelectors: #(zork)>
	3 zork
]

{ #category : 'testing' }
SUnitTest >> errorShouldntRaise [
	<ignoreNotImplementedSelectors: #(someMessageThatIsntUnderstood)>

	self someMessageThatIsntUnderstood
]

{ #category : 'private' }
SUnitTest >> expectedErrorFails [
	<expectedFailure>
	self error: 'An error that is expected'
]

{ #category : 'private' }
SUnitTest >> expectedFailureFails [
	<expectedFailure>
	self assert: false
]

{ #category : 'private' }
SUnitTest >> expectedFailurePasses [
	<expectedFailure>
	self assert: true
]

{ #category : 'private' }
SUnitTest >> failedChildProcessTest [
	"During this test forked process should signal error.
	It means that after fork we should give the process control"

	| process |
	process := [ self error: 'error from child process'] forkNamed: 'failed child for ', testSelector.
	forkedProcesses add: process.
	Processor yield
]

{ #category : 'helpers' }
SUnitTest >> failedChildProcesses [
	^forkedProcesses select: [: each | each name beginsWith: 'failed child']
]

{ #category : 'private' }
SUnitTest >> failedTestWithFailedChildProcessTest [
	"This failing test first launches a subprocess that fails and then fails."
	self failedChildProcessTest.
	Processor yield.
	self error: 'failed test with failed child process'
]

{ #category : 'accessing' }
SUnitTest >> forkedProcesses [
	^forkedProcesses
]

{ #category : 'accessing' }
SUnitTest >> forkedProcesses: aCollection [
	forkedProcesses := aCollection
]

{ #category : 'private' }
SUnitTest >> hangedChildProcessTest [

	| process |
	process := [10 seconds wait] forkNamed: #hangedChildProcessTest.
	forkedProcesses add: process
]

{ #category : 'private' }
SUnitTest >> hangedTestDueToFailedChildProcess [
	self timeLimit: 100 milliSeconds.

	self failedChildProcessTest.

	5 seconds wait
]

{ #category : 'testing' }
SUnitTest >> hasRun [
	^hasRun
]

{ #category : 'testing' }
SUnitTest >> hasSetup [
	^hasSetup
]

{ #category : 'private' }
SUnitTest >> longRunningTest [

	self timeLimit: 10 milliSeconds.
	5 seconds wait
]

{ #category : 'helpers' }
SUnitTest >> newTestCase: myTestSelector [
	| testCase |
	testCase := self class selector: myTestSelector.
	"During the #run the #tearDown logic resets to nil all inst vars of #testCase instance.
	Here is a hook to collect any required state inside the receiver so that it can be accessed directly from the receiver despite on the reset #testCase.
	#forkedProcesses variable is used to keep all processes forked during the testCase execution"
	forkedProcesses ifNil: [ forkedProcesses := OrderedCollection new ].
	testCase forkedProcesses: forkedProcesses.
	^testCase
]

{ #category : 'private' }
SUnitTest >> noop [
]

{ #category : 'testing' }
SUnitTest >> raiseDeprecationWarnings [

	| oldReaction |
	oldReaction := Deprecation reaction.
	[
		Deprecation reaction: WarnDeprecationReaction.
		self deprecatedMessage ] ensure: [ Deprecation reaction: oldReaction ]
]

{ #category : 'private' }
SUnitTest >> setRun [
	hasRun := true
]

{ #category : 'running' }
SUnitTest >> setUp [
	super setUp.
	hasSetup := true
]

{ #category : 'tests' }
SUnitTest >> testAssert [
	self assert: true.
	self deny: false
]

{ #category : 'tests' }
SUnitTest >> testChildProcessShouldNotBeStoredStronglyByTestEnvironment [

	| process weak |
	process := [   ] forkAt: Processor activePriority + 1 named: 'child test process'.
	weak := WeakArray with: process.
	process := nil.
	Smalltalk garbageCollect.

	self assert: weak first equals: nil
]

{ #category : 'tests' }
SUnitTest >> testDefects [
	| result suite error failure |
	suite := self classForTestSuite new.
	suite addTest: (error := self newTestCase: #error).
	suite addTest: (failure := self newTestCase: #fail).
	result := suite run.
	self assert: result defects asArray equals: (Array with: error with: failure).
	self
		assertForTestResult: result
		runCount: 2
		passed: 0
		failed: 1
		errors: 1
]

{ #category : 'tests' }
SUnitTest >> testDialectLocalizedException [

	self
		should: [self classForTestResult signalFailureWith: 'Foo']
		raise: self defaultTestFailure.
	self
		should: [self classForTestResult signalErrorWith: 'Foo']
		raise: self defaultTestError
]

{ #category : 'tests' }
SUnitTest >> testError [

	| case result |

	case := self newTestCase: #error.
	result := case run.
	self
		assertForTestResult: result
		runCount: 1
		passed: 0
		failed: 0
		errors: 1.

	case := self newTestCase: #errorShouldntRaise.
	result := case run.
	self
		assertForTestResult: result
		runCount: 1
		passed: 0
		failed: 0
		errors: 1
]

{ #category : 'tests' }
SUnitTest >> testErrorShouldResetWatchDog [

	| case result |

	DefaultExecutionEnvironment beActive.
	TestExecutionEnvironment new beActiveDuring: [
		case := self newTestCase: #fail.
		result := case run.
		1 seconds wait].

	self
		assertForTestResult: result
		runCount: 1
		passed: 0
		failed: 1
		errors: 0
]

{ #category : 'tests' }
SUnitTest >> testException [

	self
		should: [self error: 'foo']
		raise: self defaultTestError
]

{ #category : 'tests' }
SUnitTest >> testExecutionEnvironmentShouldBeInstalled [

	| env |
	env := self executionEnvironment.

	self assert: env class equals: TestExecutionEnvironment.
	self assert: env testCase equals: self
]

{ #category : 'tests' }
SUnitTest >> testExpectedFailure [

	| case result |
	case := self newTestCase: #expectedFailureFails.
	self deny: case shouldPass.
	result := case run.
	self
		assertForTestResult: result
		runCount: 1
		passed: 0
		failed: 0
		errors: 0
		expectedFailures: 1
]

{ #category : 'tests' }
SUnitTest >> testExpectedFailureDetection [
	self assert: self expectedFailures size equals: 3.
	self assert: (self expectedFailures includesAll: #(expectedErrorFails expectedFailureFails expectedFailurePasses))
]

{ #category : 'tests' }
SUnitTest >> testExpectedFailurePass [

	| case result |
	case := self newTestCase: #expectedFailurePasses.
	self deny: case shouldPass.
	result := case run.
	self
		assertForTestResult: result
		runCount: 1
		passed: 0
		failed: 1
		errors: 0
		expectedFailures: 0
]

{ #category : 'tests' }
SUnitTest >> testFail [

	| case result |

	case := self newTestCase: #fail.
	result := case run.

	self
		assertForTestResult: result
		runCount: 1
		passed: 0
		failed: 1
		errors: 0
]

{ #category : 'tests' }
SUnitTest >> testFailedChildProcessTest [

	| case result |
	DefaultExecutionEnvironment beActive.
	case := self newTestCase: #failedChildProcessTest.
	result := case run.

	self
		assertForTestResult: result
		runCount: 1
		passed: 0
		failed: 0
		errors: 1.
	self assertTerminationOfFailedChildProcesses
]

{ #category : 'tests' }
SUnitTest >> testFailedChildProcessTestShouldNotEffectFollowingAnotherTest [

	| result case1 case2 |
	DefaultExecutionEnvironment beActive.
	TestExecutionEnvironment new beActiveDuring: [
		case1 := self newTestCase: #failedChildProcessTest.
		result := case1 run.

		case2 := self newTestCase: #noop.
		result := case2 run].

	self
		assertForTestResult: result
		runCount: 1
		passed: 1
		failed: 0
		errors: 0.
	self assertTerminationOfFailedChildProcesses
]

{ #category : 'tests' }
SUnitTest >> testFailedTestWithFailedChildProcessTestShouldNotEffectFollowingAnotherTest [

	| result case1 case2 |
	DefaultExecutionEnvironment beActive.
	TestExecutionEnvironment new beActiveDuring: [
		case1 := self newTestCase: #failedTestWithFailedChildProcessTest.
		result := case1 run.

		case2 := self newTestCase: #noop.
		result := case2 run].

	self
		assertForTestResult: result
		runCount: 1
		passed: 1
		failed: 0
		errors: 0.
	self assertTerminationOfFailedChildProcesses
]

{ #category : 'tests' }
SUnitTest >> testFileOutResult [
	| suite result fileout |
	suite := self classForTestSuite new.
	suite
		addTest: (self newTestCase: #noop);
		addTest: (self newTestCase: #fail);
		addTest: (self newTestCase: #error).
	result := suite run.
	fileout := String streamContents: [ :aStream | result fileOutOn: aStream ].
	self
		assert: fileout
		equals:
			'3 ran, 1 passed, 0 skipped, 0 expected failures, 1 failure, 1 error, 0 passed unexpected
Failures:
SUnitTest(TestAsserter)>>#fail

Errors:
SUnitTest>>#error
'
]

{ #category : 'tests' }
SUnitTest >> testGreenTestThenLongRunningTest [

	| case result |
	DefaultExecutionEnvironment beActive.
	case := self newTestCase: #noop.
	result := case run.
	case := self newTestCase: #longRunningTest.
	result := case run.

	self
		assertForTestResult: result
		runCount: 1
		passed: 0
		failed: 0
		errors: 1
]

{ #category : 'tests' }
SUnitTest >> testHangedChildProcessTestWhenItIsAllowedToLeaveProcessesAfterTest [

	| case result hangedProcess |

	case := self newTestCase: #hangedChildProcessTest.
	case executionProcessMonitor allowTestToLeaveProcesses.
	result := case run.

	self
		assertForTestResult: result
		runCount: 1
		passed: 1
		failed: 0
		errors: 0.

	hangedProcess := forkedProcesses detect: [: each | each name = #hangedChildProcessTest].
	self assert: hangedProcess isTerminated
]

{ #category : 'tests' }
SUnitTest >> testHangedChildProcessTestWhenLeftProcessIsConsideredAsFailure [

	| case result |

	case := self newTestCase: #hangedChildProcessTest.
	case executionProcessMonitor failTestLeavingProcesses.
	result := case run.

	self
		assertForTestResult: result
		runCount: 1
		passed: 0
		failed: 0
		errors: 1
]

{ #category : 'tests' }
SUnitTest >> testHangedTestDueToFailedChildProcess [

	| case result |
	DefaultExecutionEnvironment beActive.
	case := self newTestCase: #hangedTestDueToFailedChildProcess.
	result := case run.

	self
		assertForTestResult: result
		runCount: 1
		passed: 0
		failed: 0
		errors: 1.

	self assertTerminationOfFailedChildProcesses
]

{ #category : 'tests' }
SUnitTest >> testIgnoreDeprecationWarnings [

	| oldReaction reachedHere |
	oldReaction := Deprecation reaction.
	reachedHere := false.
	[
		Deprecation reaction: IgnoreDeprecationReaction.
		"Run the default action explicitly: on the Pharo CI, SUnit makes a deprecation reaching it an error."
		[ self deprecatedMessage ]
			on: Deprecation
			do: [ :deprecation | deprecation resume: deprecation defaultAction ].
		reachedHere := true ] ensure: [ Deprecation reaction: oldReaction ].
	self assert: reachedHere
]

{ #category : 'tests' }
SUnitTest >> testIsNotRerunOnDebug [

	| case |

	case := self newTestCase: #testRanOnlyOnce.
	case run.
	case debug
]

{ #category : 'tests' }
SUnitTest >> testLongRunningTest [

	| case result |
	DefaultExecutionEnvironment beActive.
	case := self newTestCase: #longRunningTest.
	result := case run.

	self
		assertForTestResult: result
		runCount: 1
		passed: 0
		failed: 0
		errors: 1
]

{ #category : 'tests' }
SUnitTest >> testLongRunningTestThenGreenTest [

	| case result |
	DefaultExecutionEnvironment beActive.
	case := self newTestCase: #longRunningTest.
	result := case run.
	case := self newTestCase: #noop.
	result := case run.

	self
		assertForTestResult: result
		runCount: 1
		passed: 1
		failed: 0
		errors: 0
]

{ #category : 'tests' }
SUnitTest >> testRaiseDeprecationWarnings [

	| case result deprecationWasRaised oldReaction |
	case := self newTestCase: #raiseDeprecationWarnings.
	deprecationWasRaised := false.
	oldReaction := Deprecation reaction.
	"raiseDeprecationWarnings sets its own reaction; the error reaction, which the CI uses, is checked by DeprecationAsErrorTest."
	[
		[ result := case run ]
			on: Deprecation
			do: [ :e |
				deprecationWasRaised := true.
				e resume ] ] ensure: [ Deprecation reaction: oldReaction ].
	self assert: deprecationWasRaised.
	self assertEmpty: result defects asArray.
	self
		assertForTestResult: result
		runCount: 1
		passed: 1
		failed: 0
		errors: 0
]

{ #category : 'tests' }
SUnitTest >> testRan [

	| case |

	case := self newTestCase: #setRun.
	case resources do: [:each | each availableFor: case].
	[case setUp.
	case performTest] ensure: [
		self assert: case hasSetup.
		self assert: case hasRun.
		case tearDown.
		case cleanUpInstanceVariables].
	self assert: case hasSetup isNil.
	self assert: case hasRun isNil
]

{ #category : 'tests' }
SUnitTest >> testRanOnlyOnce [

	self assert: hasRanOnce ~= true.
	hasRanOnce := true
]

{ #category : 'tests' }
SUnitTest >> testResult [

	| case result |

	case := self newTestCase: #noop.
	result := case run.

	self
		assertForTestResult: result
		runCount: 1
		passed: 1
		failed: 0
		errors: 0
]

{ #category : 'tests' }
SUnitTest >> testRunning [

	10 milliSeconds wait
]

{ #category : 'tests' }
SUnitTest >> testRunningLongTime [
	self timeLimit: 3 seconds.

	2 seconds wait
]

{ #category : 'tests' }
SUnitTest >> testShould [

	self
		should: [true];
		shouldnt: [false]
]

{ #category : 'tests' }
SUnitTest >> testShouldIgnoreTimeLimitWhenTestProcessIsSuspended [
	"If you open debugger on test (by halt or error) and will not close it more then test time limit then following interaction with debugger will fail.
	As simple fix watch dog should check that test process is not suspended. It of course will open possibility to hang test execution when tested code will suspend active process by incident. But we could live with it and probably it could be addressed too in future"
	| testProcess |
	self timeLimit: 100 milliSeconds.
	testProcess := Processor activeProcess.
	[ 150 milliSeconds wait. testProcess resume ] fork.
	testProcess suspend.
	self assert: true
]

{ #category : 'tests' }
SUnitTest >> testSuite [
	| suite result |
	suite := self classForTestSuite new.
	suite
		addTest: (self newTestCase: #noop);
		addTest: (self newTestCase: #fail);
		addTest: (self newTestCase: #error).
	result := suite run.
	self
		assertForTestResult: result
		runCount: 3
		passed: 1
		failed: 1
		errors: 1
]

{ #category : 'tests' }
SUnitTest >> testWatchDogProcessShouldNotBeCatchedAsForkedProcess [
	| env |
	env := self executionEnvironment.

	self assertEmpty: env forkedProcesses
]

{ #category : 'tests' }
SUnitTest >> testWithExceptionDo [

	self
		should: [self error: 'foo']
		raise: self defaultTestError
		withExceptionDo: [:exception |
			self assert: (exception description includesSubstring: 'foo')
		]
]
