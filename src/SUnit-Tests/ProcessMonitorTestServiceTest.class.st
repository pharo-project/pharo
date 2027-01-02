Class {
	#name : 'ProcessMonitorTestServiceTest',
	#superclass : 'TestExecutionEnvironmentTestCase',
	#category : 'SUnit-Tests-Core',
	#package : 'SUnit-Tests',
	#tag : 'Core'
}

{ #category : 'helpers' }
ProcessMonitorTestServiceTest >> assertConcurrentHandleNewProcessAndCleanUpStoppingInsideFill: stopInsideFill [

	| service set kept probe adder adderErrors ctx steps oldFlag cleanUp cleanUpDone cleanUpTimedOut |
	service := ProcessMonitorTestService new.
	set := service forkedProcesses.
	kept := OrderedCollection new.

	[ set size >= 20 and: [
		probe := set copy.
		probe add: Object new.
		(probe instVarNamed: #array) size > (set instVarNamed: #array) size ] ]
		whileFalse: [ service handleNewProcess: (kept add: [ ] newProcess) ].

	adderErrors := OrderedCollection new.
	adder := [
		[ service handleNewProcess: (kept add: [ ] newProcess) ]
			on: Error do: [ :e | adderErrors add: e ] ] newProcess.

	steps := 0.
	[
		ctx := adder suspendedContext.
		ctx receiver == set and: [
			stopInsideFill
				ifTrue: [ ctx method == (WeakSet >> #noCheckNoGrowFillFrom:) ]
				ifFalse: [
					ctx method == (WeakSet >> #growTo:) and: [
						ctx stackPtr > ctx numTemps and: [
							(ctx top isKindOf: WeakArray) and: [
								ctx top ~~ (set instVarNamed: #array) ] ] ] ] ] ]
		whileFalse: [
			(steps := steps + 1) > 10000 ifTrue: [
				self fail: 'WeakSet>>#growTo: not reached' ].
			adder step ].

	oldFlag := set instVarNamed: #flag.
	cleanUpDone := Semaphore new.
	cleanUp := [ [ service cleanUpAfterTest ] ensure: [ cleanUpDone signal ] ] newProcess.
	cleanUp priority: Processor activePriority + 1.
	cleanUp resume.

	steps := 0.
	[ adder isTerminated or: [ (steps := steps + 1) > 100000 ] ] whileFalse: [ adder step ].
	adder isTerminated ifFalse: [ adder terminate ].
	cleanUpTimedOut := cleanUpDone waitTimeoutMilliseconds: 1000.
	cleanUp isTerminated ifFalse: [ cleanUp terminate ].

	self deny: cleanUpTimedOut.
	self assertEmpty: adderErrors.
	self assertEmpty: (set asArray reject: [ :each | each isKindOf: Process ]).
	self assertEmpty: service runningProcesses.
	self shouldnt: [ service handleNewProcess: (kept add: [ ] newProcess) ] raise: Error.
	"Keep oldFlag alive across stepping so weak slots are not cleared by GC before assertion"
	self assert: oldFlag isNotNil
]

{ #category : 'running' }
ProcessMonitorTestServiceTest >> createTestService [

	^ProcessMonitorTestService new
]

{ #category : 'running' }
ProcessMonitorTestServiceTest >> fork: aBlock [
	"Here we simulate fork under TestExecutionEnvironment
	which passes new process to all test services"
	| newProcess |
	newProcess := self newProcess: 'Test process' toImmediatelyExecute: aBlock.
	testService handleNewProcess: newProcess.
	newProcess resume.
	^newProcess
]

{ #category : 'running' }
ProcessMonitorTestServiceTest >> setUp [
	super setUp.

	"Following settings ensure that we are testing full behavior independently from default settings"
	testService failTestLeavingProcesses.
	testService terminateProcessesAfterTest.
	executionEnvironment activated
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testAllowRunningBackgroundProcessesToFinish [

	| semaphore processIsDone process |
	semaphore := Semaphore new.
	processIsDone := false.
	process := self fork: [ semaphore wait. processIsDone := true].
	process priority: Processor activePriority.
	semaphore signal.
	self deny: processIsDone.

	testService handleCompletedTest.

	self assert: processIsDone
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testAllowRunningBackgroundProcessesToFinishButFailTestIfItCant [

	| semaphore process wasResumed |
	semaphore := Semaphore new.
	wasResumed := false.
	process := self fork: [ semaphore wait. wasResumed := true. 10 seconds wait].
	process priority: Processor activePriority.
	semaphore signal.
	self deny: wasResumed.

	self should: [testService handleCompletedTest] raise: TestLeftRunningProcess.
	self assert: wasResumed
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testCleanUpShouldNotTerminateAllFailedProcessesWhenSuchTerminationIsDisabled [
	| process  |
	process := self fork: [ testService suspendBackgroundFailure: Error new ].
	testService disableProcessesTermination.

	testService cleanUpAfterTest.

	self deny: process isTerminated.
	self assert: testService suspendedBackgroundFailures isEmpty.
	self assert: testService forkedProcesses isEmpty
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testCleanUpShouldNotTerminateAllRunningProcessesWhenSuchTerminationIsDisabled [
	| process  |
	process := self fork: [ 10 seconds wait ].
	testService disableProcessesTermination.

	testService cleanUpAfterTest.

	self deny: process isTerminated.
	self assert: testService forkedProcesses isEmpty
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testCleanUpShouldRestoreDefaultFailingLogicForRunningProcessesCase [

	testService shouldFailTestLeavingProcesses: ProcessMonitorTestService shouldFailTestLeavingProcesses not.

	testService cleanUpAfterTest.

	self assert: testService shouldFailTestLeavingProcesses equals: ProcessMonitorTestService shouldFailTestLeavingProcesses
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testCleanUpShouldRestoreProcessTerminationLogic [

	testService shouldTerminateProcesses: ProcessMonitorTestService shouldTerminateProcesses not.

	testService cleanUpAfterTest.

	self assert: testService shouldTerminateProcesses equals: ProcessMonitorTestService shouldTerminateProcesses
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testCleanUpShouldRestoreSuspensionLogic [

	testService passBackgroundFailures.
	self deny: testService shouldSuspendBackgroundFailures.

	testService cleanUpAfterTest.
	self assert: testService shouldSuspendBackgroundFailures
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testCleanUpShouldTerminateAllFailedProcesses [
	| process  |
	process := self fork: [ testService suspendBackgroundFailure: Error new ].

	testService cleanUpAfterTest.

	self assert: process isTerminated.
	self assert: testService suspendedBackgroundFailures isEmpty.
	self assert: testService forkedProcesses isEmpty
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testCleanUpShouldTerminateAllRunningProcesses [
	| process  |
	process := self fork: [ 10 seconds wait ].

	testService cleanUpAfterTest.

	self assert: process isTerminated.
	self assert: testService forkedProcesses isEmpty
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testConcurrentHandleNewProcessDuringFillAndCleanUpAfterTest [

	self assertConcurrentHandleNewProcessAndCleanUpStoppingInsideFill: true
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testConcurrentHandleNewProcessDuringGrowAndCleanUpAfterTest [

	self assertConcurrentHandleNewProcessAndCleanUpStoppingInsideFill: false
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testDisableRunningProcessesCleanupWhenPassBackgroundFailures [

	testService passBackgroundFailures.

	self deny: testService shouldTerminateProcesses
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testDoesNotRaiseForkedProcessFailureWhenFailuresWerePassedAndMainProcessAlsoFails [

	self fork: [ testService suspendBackgroundFailure: Error new.
		Processor activeProcess suspend "To emulate process under debugger" ].

	testService passBackgroundFailures.
	testService recordTestFailure: Error new.

	self shouldnt: [testService handleCompletedTest] raise: TestFailedByForkedProcess
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testDoesNotRaiseForkedProcessFailureWhenFailuresWerePassedAndProcessCompletes [

	| process |
	process := self fork: [ testService suspendBackgroundFailure: Error new ].

	testService passBackgroundFailures.

	self assert: process isTerminated description: 'process should be terminated now'.
	self shouldnt: [testService handleCompletedTest] raise: TestFailedByForkedProcess
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testDoesNotRaiseForkedProcessFailureWhenThereWasOnlyMainProcessFailure [

	testService handleException: Error new.

	self shouldnt: [testService handleCompletedTest] raise: TestFailedByForkedProcess
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testDoesNotRaiseLeftRunningProcessWhenItAllowsThemToBe [

	| process |
	process := self fork: [ 10 seconds wait ].
	self deny: process isTerminated.

	testService allowTestToLeaveProcesses.
	self shouldnt: [testService handleCompletedTest] raise: TestLeftRunningProcess.
	self deny: process isTerminated
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testDoesNotRaiseLeftRunningProcessWhenProcessWasOnlyCreated [

	testService handleNewProcess: [  ] newProcess.

	self shouldnt: [testService handleCompletedTest] raise: TestLeftRunningProcess
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testDoesNotRaiseLeftRunningProcessWhenThereWasMainProcessFailure [

	self fork: [ 10 seconds wait].

	testService handleException: Error new.

	self shouldnt: [testService handleCompletedTest] raise: TestLeftRunningProcess
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testFailTestWhenBackgroundFailureWasPassedButMainProcessCompletesSuccessfully [

	self fork: [ testService suspendBackgroundFailure: Error new.
		Processor activeProcess suspend "To emulate process under debugger" ].

	testService passBackgroundFailures.

	self should: [testService handleCompletedTest] raise: TestFailedByForkedProcess
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testFailTestWhenBackgroundProcessWasFailedDuringFinalTryToFinishItAtTestCompletionTime [
	"ProcessMonitor tries to allow the left running processes to terminate during the test completion.
	Such running processes can fail at this stage and this test is to cover this scenario.
	The complex assertion logic here is to reliably simulate this scenario.
	The error processing envolves many message sends and it increases the chances for the process to be preempted.
	Therefore a single iteration is not always enough to get the expected corner case.
	Thus the function under the test is repeated in the loop"

	| semaphore processIsDone process |
	semaphore := Semaphore new.
	processIsDone := false.
	process := self fork: [
		           semaphore wait.
		           processIsDone := true.
		           1 / 0 ].
	process priority: Processor activePriority.
	semaphore signal.
	self deny: processIsDone.

	[
	[ testService handleCompletedTest ]
		on: TestLeftRunningProcess
		do: [ :err | err retry ].
	self assert: false description: 'should fail with error' ]
		on: TestFailedByForkedProcess
		do: [ :err |  ].
	self assert: processIsDone
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testFailTestWhenItIsCompletedWithBackgroundFailures [

	self fork: [ testService suspendBackgroundFailure: Error new ].

	self should: [testService handleCompletedTest] raise: TestFailedByForkedProcess
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testFailTestWhenItIsCompletedWithBackgroundFailuresAndRunningProcesses [

	self fork: [ testService suspendBackgroundFailure: Error new ].
	self fork: [ 10 seconds wait ].

	self
		should: [
			[testService handleCompletedTest]
				on: TestFailedByForkedProcess do: [ :err | err resumeUnchecked: true ]]
		raise: TestLeftRunningProcess
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testFailTestWhenItIsCompletedWithRunningProcesses [

	self fork: [ 10 seconds wait ].

	self should: [testService handleCompletedTest] raise: TestLeftRunningProcess
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testFuelAfterMaterializationInitializesMutex [

	| materialized |
	materialized := ProcessMonitorTestService new.
	materialized executionEnvironment: executionEnvironment.
	materialized instVarNamed: #mutex put: nil.
	materialized fuelAfterMaterialization.

	self assert: (ProcessMonitorTestService fuelIgnoredInstanceVariableNames includes: 'mutex').
	self deny: (materialized isTestProcessFailed: Processor activeProcess).
	self deny: materialized isMainTestProcessFailed.
	self assertEmpty: materialized testBackgroundFailures.
	self assertEmpty: materialized suspendedBackgroundFailures.
	self shouldnt: [ materialized passBackgroundFailures ] raise: MessageNotUnderstood
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testGettingBackgroundFailuresFromEnvironment [
	| mainError backgroundError |
	mainError := Error new messageText: 'mainProcessError'.
	backgroundError := Error new messageText: 'backgroundError'.
	self fork: [ testService recordTestFailure: backgroundError ].
	testService recordTestFailure: mainError.

	self assert: executionEnvironment backgroundFailures equals: testService testBackgroundFailures.
	self assertCollection: executionEnvironment backgroundFailures asSet hasSameElements: {backgroundError}
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testGettingFailuresFromEnvironment [
	| mainError backgroundError |
	mainError := Error new messageText: 'mainProcessError'.
	backgroundError := Error new messageText: 'backgroundError'.
	self fork: [ testService recordTestFailure: backgroundError ].
	testService recordTestFailure: mainError.

	self assert: executionEnvironment failures equals: testService testFailures.
	self assertCollection: executionEnvironment failures asSet hasSameElements: {mainError. backgroundError}
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testGettingForkedProcessesFromEnvironment [

	| process |
	process := self fork: [ ].

	self assert: executionEnvironment forkedProcesses equals: testService forkedProcesses.
	self assert: executionEnvironment forkedProcesses asArray equals: {process}
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testGettingServiceFromEnvironment [

	self assert: executionEnvironment processMonitor identicalTo: testService
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testGettingServiceFromTestCase [

	| actual |
	executionEnvironment beActiveDuring: [
		actual := self executionProcessMonitor
	].

	self assert: actual identicalTo: testService
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testHasDefaultFailingStrategyForRunningProcesses [

	testService := ProcessMonitorTestService new.

	self assert: testService shouldFailTestLeavingProcesses isNotNil.
	self assert: testService shouldFailTestLeavingProcesses equals: ProcessMonitorTestService shouldFailTestLeavingProcesses
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testHasDefaultTerminationStrategyForRunningProcesses [

	testService := ProcessMonitorTestService new.

	self assert: testService shouldTerminateProcesses isNotNil.
	self assert: testService shouldTerminateProcesses equals: ProcessMonitorTestService shouldTerminateProcesses
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testHasEmptyForkedProcessesByDefault [

	self assert: testService forkedProcesses isEmpty
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testHasEmptySuspendedBackgroundFailuresByDefault [

	self assert: testService suspendedBackgroundFailures isEmpty
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testIgnoreDirtyTestErrors [

	testService handleException: TestLeftRunningProcess new.
	self assert: testService testFailures isEmpty.

	testService handleException: TestFailedByForkedProcess new.
	self assert: testService testFailures isEmpty
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testIsMainTestProcessFailed [

	executionEnvironment activated.

	self deny: testService isMainTestProcessFailed.

	testService recordTestFailure: Error new.
	self assert: executionEnvironment isMainTestProcessFailed
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testIsTestProcessFailed [

	| process |
	self deny: (testService isTestProcessFailed: #process).

	process := self fork: [testService recordTestFailure: Error new].
	self assert: (testService isTestProcessFailed: process).
	self deny: (testService isTestProcessFailed: #anotherProcess)
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testPassBackgroundFailuresWhenSuspensionLogicIsDisabled [
	| process error errorWasPassed |
	errorWasPassed := false.
	error := Error new messageText: 'test error'.
	process := self fork: [ Processor activeProcess suspend. error signal ].

	testService disableBackgroudFailuresSuspension.
	self deny: testService shouldSuspendBackgroundFailures.

	process on: UnhandledError do: [ :err | errorWasPassed := true ].
	process resume.

	self assert: errorWasPassed.
	self assert: process isTerminated description: 'process should be terminated now'
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testRecordMainTestProcessError [

	| error |
	error := Error new.

	testService handleException: error.

	self
		assert: (testService testFailures at: Processor activeProcess)
		equals: error
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testRecordMainTestProcessUnhandledError [

	| error |
	error := UnhandledError new.

	testService handleException: error.

	self
		assert: (testService testFailures at: Processor activeProcess)
		equals: error
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testResumeFailedProcessWhenItFailsTestWithUnhandledError [
	"Test with background failures is failing with TestFailedByForkedProcess.
	In case when it is unhandled (when we debug the test) it should resume all background failures"
	| executed failedProcess |
	executed := false.
	failedProcess := self fork: [testService suspendBackgroundFailure: Error new. executed := true ].
	self assert: failedProcess isSuspended.

	self runWithNoHandlers: [
		[testService handleCompletedTest] on: UnhandledError do: [ :err |
			self deny: failedProcess isSuspended]
	].

	self assert: executed
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testResumeFailedProcessesWhenTestFailureIsUnhandled [
	| executed |
	executed := false.
	self fork: [ testService suspendBackgroundFailure: Error new. executed := true ].
	self deny: executed.

	testService handleException: Error new. "UnhandledError always started with original error signal"
	testService handleException: UnhandledError new.
	self assert: executed.
	"Unhandled exception opens debugger and therefore any new errors should not be suspended"
	self deny: testService shouldSuspendBackgroundFailures
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testShouldSuspendBackgroundFailuresByDefault [

	self assert: testService shouldSuspendBackgroundFailures
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testStoreAllForkedProcesses [

	| process |
	process := self fork: [ ].

	self assert: (testService forkedProcesses includes: process)
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testSuspendBackgroundError [

	| process error suspendedError |
	error := Error new messageText: 'test error'.

	process := self fork: [ error signal ].

	self assert: process isSuspended.
	suspendedError := testService suspendedBackgroundFailures at: process.
	self assert: suspendedError class equals: UnhandledError.
	self assert: suspendedError exception identicalTo: error
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testSuspendBackgroundWarning [

	| process warning suspendedError |
	warning := Warning new.
	process := self fork: [ warning signal ].

	self assert: process isSuspended.
	suspendedError := testService suspendedBackgroundFailures at: process.
	self assert: suspendedError class equals: UnhandledError.
	self assert: suspendedError exception identicalTo: warning
]

{ #category : 'tests' }
ProcessMonitorTestServiceTest >> testTerminateRunningProcessesTerminatesProcessForkedInEnsure [

	| started spawnedProcess spawnedStarted firstProcess |
	started := Semaphore new.
	spawnedStarted := Semaphore new.
	firstProcess := self fork: [
		[ started signal. Semaphore new wait ]
			ensure: [
				spawnedProcess := self fork: [
					spawnedStarted signal.
					Semaphore new wait ] ] ].
	started wait.

	testService terminateRunningProcesses.

	self assert: firstProcess isTerminated.
	self assert: spawnedProcess isNotNil.
	self assert: spawnedProcess isTerminated
]
