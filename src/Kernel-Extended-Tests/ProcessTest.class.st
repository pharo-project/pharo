"
A ProcessTest holds test cases for generic Process-related behaviour.
"
Class {
	#name : 'ProcessTest',
	#superclass : 'TestCase',
	#category : 'Kernel-Extended-Tests-Processes',
	#package : 'Kernel-Extended-Tests',
	#tag : 'Processes'
}

{ #category : 'helpers' }
ProcessTest >> assertTerminating: aBlock byProcessesAt: firstPriority and: otherPriorities [
	"Terminate the process of aBlock from one process at firstPriority, and from processes at otherPriorities
	that run while the first one is preempted in #terminate. Do so for each point where it can be preempted.
	aBlock has to stop on its own, and to evaluate its argument when it is unwound."

	| point reached |
	point := 0.
	[
		| process terminate first done unwound |
		point := point + 1.
		unwound := 0.
		done := Semaphore new.
		process := [ aBlock value: [ unwound := unwound + 1 ] ] forkAt: Processor activePriority + 1.
		terminate := [ process terminate. process isTerminated ifTrue: [ done signal ] ].
		first := terminate newProcess.
		first priority: firstPriority.

		reached := self step: first toPreemption: point.
		otherPriorities do: [ :each | terminate forkAt: each ].
		self waitForProcessesDownTo: (otherPriorities min min: firstPriority).
		first resume.

		"Each #terminate has to return, after the end of the process. The time limit is only for the failures."
		otherPriorities size + 1 timesRepeat: [
			self deny: (done waitTimeoutSeconds: 2) description: [ '#terminate does not return after the end, preempted at point ' , point asString ] ].
		self assert: unwound equals: 1.
		reached ] whileTrue
]

{ #category : 'helpers' }
ProcessTest >> assertTerminatingAProcessRemovedFromItsSemaphoreWhile: aBlock waitsForTheSameSemaphore: isSameSemaphore [
	"As in Semaphore>>terminateProcess: the process still names the semaphore, but is not in its list. Another process
	evaluates aBlock at each point where the terminator enters a method. While the process unwinds, it waits for a
	semaphore. Only #signal may wake it up."

	| point reached |
	point := 0.
	[
		| semaphore gate done unwound process first |
		point := point + 1.
		semaphore := Semaphore new.
		gate := isSameSemaphore ifTrue: [ semaphore ] ifFalse: [ Semaphore new ].
		done := Semaphore new.
		unwound := 0.
		process := [ [ [ semaphore wait ] repeat ] ensure: [ gate wait. unwound := unwound + 1 ] ]
			           forkAt: Processor activePriority + 1.
		semaphore removeFirst.

		first := [ process terminate. done signal ] newProcess.
		reached := self step: first toPreemption: point.
		reached ifTrue: [
			[ aBlock value: process. done signal ] fork.
			self waitForProcessesDownTo: Processor activePriority ].
		first resume.
		self waitForProcessesDownTo: Processor activePriority.
		self assert: unwound equals: 0.
		self assert: (gate includes: process).
		"It must not be in two lists"
		isSameSemaphore ifFalse: [ self assert: semaphore isEmpty ].

		gate signal.
		self deny: (done waitTimeoutSeconds: 2).
		reached ifTrue: [ self deny: (done waitTimeoutSeconds: 2) ].
		self assert: process isTerminated.
		self assert: unwound equals: 1.
		reached ] whileTrue
]

{ #category : 'helpers' }
ProcessTest >> handleError: anError [
	"I am the error handler of a process in a test: keep it, as a debugger does"

	Processor activeProcess suspend
]

{ #category : 'helpers' }
ProcessTest >> handleWarning: aWarning [
	"I am the warning handler of a process in a test: keep it, as a debugger does"

	Processor activeProcess suspend
]

{ #category : 'tests' }
ProcessTest >> recursive [

	"To test stack overflow"
	self recursive
]

{ #category : 'running' }
ProcessTest >> setUp [
	super setUp.

	self executionProcessMonitor disable
]

{ #category : 'helpers' }
ProcessTest >> step: aProcess toPreemption: anInteger [
	"Step aProcess until it has entered anInteger methods or blocks: this is where the virtual machine can preempt it,
	and not at the send of a primitive. Answer false if it gets to its end, or to the wait in #terminate, before."

	| remaining context caller |
	remaining := anInteger.
	[ remaining > 0 ] whileTrue: [
		caller := aProcess suspendedContext.
		aProcess step.
		aProcess isTerminated ifTrue: [ ^ false ].
		context := aProcess suspendedContext.
		(context method selector = #doTerminationFromAnotherProcess and: [
			 (InstructionStream on: context method pc: context pc) selectorToSendOrSelf = #wait ]) ifTrue: [ ^ false ].
		(context sender == caller and: [ context pc = context startpc ]) ifTrue: [ remaining := remaining - 1 ] ].
	^ true
]

{ #category : 'tests' }
ProcessTest >> testActiveProcessFromProcesor [

	| processFromProcessor activeProcess |
	activeProcess := [ processFromProcessor := Processor activeProcess ] forkAt: Processor activePriority + 1.

	self assert: processFromProcessor identicalTo: activeProcess
]

{ #category : 'tests' }
ProcessTest >> testActiveProcessFromProcesorShouldUseInstalledEffectiveProcess [

	| processFromProcessor activeProcess effectiveProcess |
	effectiveProcess := [ (Delay forSeconds: 10) wait ] forkAt: Processor activePriority + 1.
	activeProcess := [ processFromProcessor := Processor activeProcess ] newProcess.
	activeProcess
		priority: Processor activePriority + 1;
		effectiveProcess: effectiveProcess;
		resume.

	self assert: processFromProcessor identicalTo: effectiveProcess
]

{ #category : 'tests' }
ProcessTest >> testChangingOtherPriorityAffectsScheduling [

	| val sem proc1 proc2 |
	val := #(  ).
	sem := Semaphore new.
	proc1 := [
	         val := val copyWith: 1.
	         sem signal ] forkAt: Processor activePriority - 3.
	proc2 := [
	         val := val copyWith: 2.
	         sem signal ] forkAt: Processor activePriority - 2.

	proc1 priority: Processor activePriority - 1.
	self assert: val equals: #(  ). "Sanity check"
	sem wait.
	"proc1 is recognized as higher-priority than proc2.
	We get the processor back before proc2 runs."
	self assert: val equals: #( 1 ).
	sem wait.
	self assert: val equals: #( 1 2 )
]

{ #category : 'tests' }
ProcessTest >> testChangingOtherPriorityLowerDuringSemaphoreWait [

	| semaphore hasBlockRun backgroundProcess |
	semaphore := Semaphore new.
	hasBlockRun := false.
	backgroundProcess := [
	                     semaphore wait.
	                     hasBlockRun := true ] forkAt:
		                     Processor activePriority + 1.
	self assert: backgroundProcess suspendingList equals: semaphore. 
	self deny: hasBlockRun. "Process is blocked on Semaphore"
	backgroundProcess priority: Processor activePriority - 1.
	self deny: hasBlockRun. "Still waiting on Semaphore"
	self assert: backgroundProcess suspendingList equals: semaphore.
	semaphore signal.
	self deny: hasBlockRun. "Lowered priority respected when signaling semaphore"
	backgroundProcess priority: Processor activePriority + 1.
	self assert: hasBlockRun. "Preempted as normal"
]

{ #category : 'tests' }
ProcessTest >> testChangingOtherPriorityPreemptsCurrentProcess [

	| hasBlockRun backgroundProcess |
	hasBlockRun := false.
	backgroundProcess := [ hasBlockRun := true ] forkAt:
		                     Processor activePriority - 1.
	self deny: hasBlockRun. "We continue running."
	backgroundProcess priority: Processor activePriority + 1.
	self assert: hasBlockRun "We have been preempted."
]

{ #category : 'tests' }
ProcessTest >> testChangingOtherPriorityRaiseDuringSemaphoreWait [

	| semaphore hasBlockRun backgroundProcess |
	semaphore := Semaphore new.
	hasBlockRun := false.
	backgroundProcess := [
	                     semaphore wait.
	                     hasBlockRun := true ] forkAt:
		                     Processor activePriority + 1.
	self assert: backgroundProcess suspendingList equals: semaphore.
	self deny: hasBlockRun. "Process is blocked on Semaphore"
	backgroundProcess priority: Processor activePriority + 2.
	self deny: hasBlockRun. "Still waiting on Semaphore"
	self assert: backgroundProcess suspendingList equals: semaphore.
	semaphore signal.
	self assert: hasBlockRun
]

{ #category : 'tests' }
ProcessTest >> testChangingPriorityRespectsTheProcessPreemptionSettings [
	"test whether #priority: preempts active process to allow higher priority processes run;
	#priority behavior reflects the processPreemptionYields setting - for false the active
	process gets to the front of the queue while for true (default) it goes to the end"

	| val highPriority |
	val := nil.
	highPriority := 70.

	[
		[ val := false ] forkAt: highPriority + 1.
		[ val := true ] forkAt: highPriority.
		Processor activeProcess priority: highPriority.
	]	forkAt: highPriority + 2.

	self assert: val equals: Smalltalk vm processPreemptionYields
]

{ #category : 'tests' }
ProcessTest >> testChangingPriorityYieldsCurrentProcess [

	| val highPriority |
	val := 0.
	highPriority := 70.

	[
		[ val := 1 ] forkAt: highPriority + 1.

		Processor activeProcess priority: highPriority.
		val := 2
	] forkAt: highPriority + 2.

	self assert: val equals: 2
]

{ #category : 'tests' }
ProcessTest >> testFork [

	| hasBlockRun block return checkAssert |
	checkAssert := Semaphore new.
	hasBlockRun := false.
	block := [ hasBlockRun := true. checkAssert signal.].
	return := block fork.

	"Returns immediately, forked block not yet run"
	self deny: hasBlockRun.

	"Returns a process - Blue book specifies that it returns the block itself"
	self assert: (return isKindOf: Process).

	"Forked process has been scheduled"
	checkAssert wait.
	self assert: hasBlockRun
]

{ #category : 'tests' }
ProcessTest >> testForkAtHigherPriority [
	| hasBlockRun |
	hasBlockRun := false.
	[ hasBlockRun := true ] forkAt: Processor activeProcess priority + 1.

	"Preempts current process"
	self assert: hasBlockRun
]

{ #category : 'tests - exception handlers' }
ProcessTest >> testInjectingExceptionHandlerFromProcessItself [
	| error interceptedError process interrupted |
	DefaultExecutionEnvironment beActive.
	error := Error new messageText: 'test error'.
	interrupted := true.
	process := [ Processor activeProcess
		on: Error
		do: [ :err | interceptedError := err ].
	error signal.
	interrupted := false ] fork.

	[ process isTerminated ] whileFalse: [ Processor yield ].

	self assert: interceptedError identicalTo: error.
	self assert: interrupted
]

{ #category : 'tests - exception handlers' }
ProcessTest >> testInjectingExceptionHandlerIntoNotRunningProcess [
	| error interceptedError process interrupted |
	DefaultExecutionEnvironment beActive.
	error := Error new messageText: 'test error'.
	interrupted := true.
	process := [ error signal.
	interrupted := false ] newProcess.
	process
		on: Error
		do: [ :err | interceptedError := err ].
	process resume.
	[ process isTerminated ] whileFalse: [ Processor yield ].

	self assert: interceptedError identicalTo: error.
	self assert: interrupted
]

{ #category : 'tests - exception handlers' }
ProcessTest >> testInjectingExceptionHandlerIntoProcessWithArg [
	| error interceptedError process interrupted processArg |
	DefaultExecutionEnvironment beActive.
	error := Error new messageText: 'test error'.
	interrupted := true.
	process := [ :arg |
	processArg := arg.
	error signal.
	interrupted := false ] newProcessWith: #(#arg).
	process
		on: Error
		do: [ :err | interceptedError := err ].
	process resume.
	[ process isTerminated ] whileFalse: [ Processor yield ].

	self assert: interceptedError identicalTo: error.
	self assert: interrupted.
	self assert: processArg equals: #arg
]

{ #category : 'tests - exception handlers' }
ProcessTest >> testInjectingExceptionHandlerIntoRunningProcess [
	| error interceptedError process sema started interrupted |
	DefaultExecutionEnvironment beActive.
	error := Error new messageText: 'test error'.
	sema := Semaphore new.
	started := false.
	interrupted := true.
	process := [ started := true.
	sema wait.
	error signal.
	interrupted := false ] newProcess.
	process resume.
	[ started ] whileFalse: [ Processor yield ].

	process
		on: Error
		do: [ :err | interceptedError := err ].

	sema signal.
	[ process isTerminated ] whileFalse: [ Processor yield ].

	self assert: interceptedError identicalTo: error.
	self assert: interrupted
]

{ #category : 'tests - exception handlers' }
ProcessTest >> testInjectingMultipleExceptionHandlersIntoNotRunningProcess [

	| error process lastHandler firstHandler |
	DefaultExecutionEnvironment beActive.
	firstHandler := lastHandler := false.
	process := [ error signal ] newProcess.
	process on: ZeroDivide do: [ :err | firstHandler := true ].
	process on: Error do: [ :err | lastHandler := true ].

	error := ZeroDivide new.
	process resume.
	[process isTerminated] whileFalse: [ Processor yield ].
	self assert: firstHandler.
	self deny: lastHandler.

	firstHandler := lastHandler := false.
	process := [ error signal ] newProcess.
	process on: ZeroDivide do: [ :err | firstHandler := true ].
	process on: Error do: [ :err | lastHandler := true ].

	error := Error new.
	process resume.
	[process isTerminated] whileFalse: [ Processor yield ].
	self deny: firstHandler.
	self assert: lastHandler
]

{ #category : 'tests - exception handlers' }
ProcessTest >> testInjectingMultipleExceptionHandlersIntoRunningProcess [

	| error process lastHandler firstHandler sema started |
	DefaultExecutionEnvironment beActive.
	started := firstHandler := lastHandler := false.
	sema := Semaphore new.
	process := [started := true. sema wait. error signal ] fork.
	[started] whileFalse: [ Processor yield ].
	process on: ZeroDivide do: [ :err | firstHandler := true ].
	process on: Error do: [ :err | lastHandler := true ].

	error := ZeroDivide new.
	sema signal.
	[process isTerminated] whileFalse: [ Processor yield ].
	self assert: firstHandler.
	self deny: lastHandler.

	started := firstHandler := lastHandler := false.
	sema := Semaphore new.
	process := [started := true. sema wait. error signal ] fork.
	[started] whileFalse: [ Processor yield ].
	process on: ZeroDivide do: [ :err | firstHandler := true ].
	process on: Error do: [ :err | lastHandler := true ].

	error := Error new.
	sema signal.
	[process isTerminated] whileFalse: [ Processor yield ].
	self deny: firstHandler.
	self assert: lastHandler
]

{ #category : 'tests' }
ProcessTest >> testIsNotSuspendedWhenItIsActiveProcess [

	| semaphore suspended |
	semaphore := Semaphore new.
	[ suspended := Processor activeProcess isSuspended. semaphore signal ] fork.
	semaphore wait.
	self deny: suspended
]

{ #category : 'tests' }
ProcessTest >> testIsNotSuspendedWhenItIsRunningButNotActiveProcess [

	| semaphore process |
	semaphore := Semaphore new.
	process := [ semaphore signal. Processor yield ] fork.
	semaphore wait.
	self assert: process isReady.
	self deny: process isTerminated.
	self deny: process isSuspended
]

{ #category : 'tests' }
ProcessTest >> testIsNotSuspendedWhenItIsTerminated [

	| semaphore process |
	semaphore := Semaphore new.
	process := [ semaphore signal] fork.
	semaphore wait.
	self assert: process isTerminated.
	self deny: process isSuspended
]

{ #category : 'tests' }
ProcessTest >> testIsNotTerminatedWhenItIsInsideLastTerminationMethod [

	| process processBody |
	"We do not use a constant block, it has no context when executing"
	processBody := [ #test yourself].
	process := processBody newProcess.

	[process step.
	self deny: process isTerminated.
	process suspendedContext isBottomContext] whileTrue.

	[process step.
	process suspendedContext isBottomContext] whileFalse: [
		self deny: process isTerminated ].

	[process step.
	self deny: process isTerminated.
	process suspendedContext isBottomContext ] whileTrue.
	"Notice that stepping delegates terminateRealActive to terminateActive"
	self assert: process suspendedContext selector equals: #terminateActive.
	self deny: process isTerminated
]

{ #category : 'tests' }
ProcessTest >> testIsNotTerminatedWhenItIsJustStartedByEnteringMainBlock [

	| process processBody |
	"this test works only on fullblocks with home context (due to isBottomContext)"
	processBody := [ #test yourself].
	process := processBody newProcess.

	[process step.
	self deny: process isTerminated]
		doWhileTrue: [ process suspendedContext isBottomContext ].

	self assert: process suspendedContext closure identicalTo: processBody.
	self deny: process isTerminated
]

{ #category : 'tests' }
ProcessTest >> testIsNotTerminatedWhenItIsNotStarted [

	| process |
	process := [  ] newProcess.

	self deny: process isTerminated
]

{ #category : 'tests' }
ProcessTest >> testIsSelfEvaluating [
	self assert: Processor printString equals: 'Processor'
]

{ #category : 'tests' }
ProcessTest >> testIsSuspendedWhenItIsNotStartedYet [

	| process |
	process := [  ] newProcess.
	self assert: process isSuspended
]

{ #category : 'tests' }
ProcessTest >> testIsTerminatedAfterManualTermination [

	| process |
	process := [ (Delay forSeconds: 10) wait ] forkAt: Processor activePriority + 1.
	self deny: process isTerminated.

	process terminate.
	self assert: process isTerminated
]

{ #category : 'tests' }
ProcessTest >> testIsTerminatedAfterSelfTermination [

	| process |
	process := [  ] forkAt: Processor activePriority + 1.

	self assert: process isTerminated
]

{ #category : 'tests' }
ProcessTest >> testIsTerminatedForProcessSubclass [

	| subclass process |
	subclass := Process newAnonymousSubclass.
	process := subclass forContext: [ 3 ] asContext priority: Processor activePriority.
	self deny: process isTerminated.
	process terminate.
	self assert: process isTerminated
]

{ #category : 'tests - termination' }
ProcessTest >> testIsTerminatingForcedTermination [
	| process unwound started terminator unwindChecks terminationSemaphore |
	unwound := false.
	started := false.
	terminationSemaphore := Semaphore new.
	terminationSemaphore signal.
	process := [ started := true.
	[ terminationSemaphore
		wait;
		wait ]
		ensure: [ terminator := Processor activeProcess.
			unwindChecks value.
			unwound := true ] ] newProcess.
	process priority: Processor activePriority - 1.

	self assert: process isSuspended.
	self deny: process isTerminating.
	self deny: process isTerminated.
	self deny: started.
	self deny: unwound.

	process resume.
	[ terminationSemaphore isSignaled ] whileTrue: [ (Delay forMilliseconds: 5) wait ].
	self deny: process isSuspended.
	self deny: process isTerminating.
	self deny: process isTerminated.
	self assert: started.
	self deny: unwound.
	self deny: terminator identicalTo: process.

	terminationSemaphore signal.
	"This will run the #ensure: block and block on the Semaphore."
	process terminate.
	"We want these checks to run during unwinding, so we need to cheat a bit."
	unwindChecks := [ self assert: process isSuspended.
	"We're inside of #terminate."
	self assert: process isTerminating.
	"Still unwinding, so not finished."
	self deny: process isTerminated.
	self assert: started.
	"Not unwound yet."
	self deny: unwound.
	self assert: terminator identicalTo: process ].

	[ process isTerminated ] whileFalse: [  (Delay forMilliseconds: 5) wait  ].
	self deny: process isSuspended.
	self assert: process isTerminating.
	self assert: process isTerminated.
	self assert: started.
	self assert: unwound.
	self assert: terminator identicalTo: process
]

{ #category : 'tests - termination' }
ProcessTest >> testIsTerminatingForcedTerminationWithoutRunning [
	| process unwound started terminator |
	unwound := false.
	started := false.
	process := [ started := true.
	[ Semaphore new wait ]
		ensure: [ terminator := Processor activeProcess.
			unwound := true ] ] newProcess.
	"This will prevent the process from getting a chance to run.
	Effectively the pc of suspendedContext will be equal to startpc."
	process priority: Processor systemBackgroundPriority.

	self assert: process isSuspended.
	self deny: process isTerminating.
	self deny: process isTerminated.
	self deny: started.
	self deny: unwound.

	process resume.
	self deny: process isSuspended.
	self deny: process isTerminating.
	self deny: process isTerminated.
	self deny: unwound.

	process terminate.
	self deny: process isSuspended.
	self assert: process isTerminating.
	self assert: process isTerminated.
	"The process never ran"
	self deny: started.
	"No unwind blocks were ever activated, so the next two lines can't be true."
	self deny: unwound.
	self deny: terminator identicalTo: process
]

{ #category : 'tests - termination' }
ProcessTest >> testIsTerminatingNormalTermination [
	| sem process unwound started terminator |
	sem := Semaphore new.
	unwound := false.
	started := false.
	process := [ started := true.
	[ sem wait ]
		ensure: [ terminator := Processor activeProcess.
			unwound := true ] ] forkAt: Processor activePriority - 1.
	self deny: process isSuspended.
	self deny: process isTerminating.
	self deny: process isTerminated.
	self deny: started.
	self deny: unwound.

	sem signal.
	self waitForProcessTermination: process.
	"#terminate will be sent by the process itself after its context has finished (see BlockClosure>>newProcess)"
	self deny: process isSuspended.
	self assert: process isTerminating.
	self assert: process isTerminated.
	self assert: started.
	"When inside of an unwind context, that unwind context needs run through."
	self assert: unwound.
	"A process should terminte itself."
	self assert: terminator identicalTo: process
]

{ #category : 'tests' }
ProcessTest >> testIsWaiting [

	| semaphore process |
	semaphore := Semaphore new.
	process := [ semaphore wait. Processor yield.  ] fork.
	self assert: process isReady.
	self deny: process isWaiting.
	Processor yield.
	self assert: process isWaiting.
	semaphore signal.
	self deny: process isWaiting.
]

{ #category : 'tests - creation' }
ProcessTest >> testNewProcess [

	| hasBlockRun block return |
	hasBlockRun := false.
	block := [ hasBlockRun := true ].
	return := block newProcess.

	"Returns immediately"
	self deny: hasBlockRun.

	"Returns a process - Blue book specifies the block"
	self assert: (return isKindOf: Process).

	"Forked process has not been scheduled"
	self assert: return isSuspended
]

{ #category : 'tests - creation' }
ProcessTest >> testNewProcessWith [

	| hasBlockRun block process passedArguments receivedArgument1 receivedArgument2 |
	hasBlockRun := false.
	block := [ :a :b |
		receivedArgument1 := a.
		receivedArgument2 := b.
		hasBlockRun := true ].
	passedArguments := #(1 2).
	process := block newProcessWith: passedArguments.

	"Returns immediately"
	self deny: hasBlockRun.

	self assert: (process isKindOf: Process).

	"Process has not been scheduled"
	self assert: process isSuspended.

	process resume.
	[process isTerminated] whileFalse: [ Processor yield ].

	"Each element in the collection argument was passed separately to the block"
	self assert: { receivedArgument1. receivedArgument2 } equals: passedArguments
]

{ #category : 'tests' }
ProcessTest >> testNormalProcessCompletionWithLeftEffectiveProcess [

	| effectiveProcess activeProcess |
	effectiveProcess := [ (Delay forSeconds: 10) wait ] forkAt: Processor activePriority + 1.
	activeProcess := [ Processor activeProcess suspend. ] forkAt: Processor activePriority + 1.
	activeProcess effectiveProcess: effectiveProcess.

	activeProcess resume.

	self assert: activeProcess isTerminated.
	self deny: effectiveProcess isTerminated.
	effectiveProcess terminate
]

{ #category : 'tests' }
ProcessTest >> testNormalProcessWithArgsCompletionWithLeftEffectiveProcess [

	| effectiveProcess activeProcess |
	effectiveProcess := [ (Delay forSeconds: 10) wait ] forkAt: Processor activePriority + 1.
	activeProcess := [:arg | Processor activeProcess suspend. ] newProcessWith: #(1).
	activeProcess
		priority: Processor activePriority + 1;
		resume.
	activeProcess effectiveProcess: effectiveProcess.

	activeProcess resume.

	self assert: activeProcess isTerminated.
	self deny: effectiveProcess isTerminated.
	effectiveProcess terminate
]

{ #category : 'tests - termination' }
ProcessTest >> testProcessFaithfulTermination [
	"When terminating a process, unwind blocks should be evaluated as if they were executed by the process being terminated."

	| process |
	[[process := Processor activeProcess.
		Processor activeProcess suspend] ensure: [
		self assert: process = Processor activeProcess]
	] fork.
	Processor yield.
	process terminate.
	self assert: process isTerminated
]

{ #category : 'tests' }
ProcessTest >> testRaisingPriorityOfActiveProcessDoesNotFork [

	| process oldPriority forked before afterRaise |
	self executionProcessMonitor enable. "setUp disables it"
	process := Processor activeProcess.
	oldPriority := process priority.
	forked := self executionProcessMonitor forkedProcesses.
	before := forked size.
	process priority: oldPriority + 1.
	afterRaise := forked size.
	"Lower priority before assertions so we don't remain at high priority in case of failure"
	process priority: oldPriority.
	"No fork when raising priority"
	self assert: afterRaise equals: before.
	"Fork required to lower priority"
	self assert: forked size equals: before + 1.

]

{ #category : 'tests' }
ProcessTest >> testRealActiveProcessFromProcesor [

	| processFromProcessor activeProcess |
	activeProcess := [ processFromProcessor := Processor realActiveProcess ] forkAt: Processor activePriority + 1.

	self assert: processFromProcessor identicalTo: activeProcess
]

{ #category : 'tests' }
ProcessTest >> testRealActiveProcessFromProcesorShouldIgnoreInstalledEffectiveProcess [

	| processFromProcessor activeProcess effectiveProcess |
	effectiveProcess := [ (Delay forSeconds: 10) wait ] forkAt: Processor activePriority + 1.
	activeProcess := [ processFromProcessor := Processor realActiveProcess ] newProcess.
	activeProcess
		priority: Processor activePriority + 1;
		effectiveProcess: effectiveProcess;
		resume.

	self assert: processFromProcessor identicalTo: activeProcess
]

{ #category : 'tests - termination' }
ProcessTest >> testResumeAfterBCR [

	| expr executedReturnTwo error sync |
	expr := true.
	executedReturnTwo := false.
	error := false.
	sync := Semaphore new.
	[[[[expr ifTrue: [^1].
	       executedReturnTwo := true. ^2]
	        on: BlockCannotReturn
	        do: #resume]
			on: Error
			do: [error := true]]
		ensure: [sync signal]] fork.
	sync wait.
	self deny: executedReturnTwo.
	self assert: error
]

{ #category : 'tests' }
ProcessTest >> testSchedulingHigherPriorityServedFirst [
    "The first process to run will pass straight through the gate
    while the other waits for the assert to whichRan."

	"Even though the low priority process is waiting longer,
	the higher priority process should run first."

	| gate checkAssert whichRan |
	gate := Semaphore new signal.
	checkAssert := Semaphore new.

	[ gate wait. whichRan := 11. checkAssert signal ] forkAt: 11.
	[ gate wait. whichRan := 12. checkAssert signal ] forkAt: 12.

	checkAssert wait.
	self assert: whichRan=12 description: 'Second scheduled but higher priority should run first'.
	gate signal.

	checkAssert wait.
	self assert: whichRan=11 description: 'First scheduled but lower priority should run after'
]

{ #category : 'tests' }
ProcessTest >> testSchedulingSamePriorityFirstComeFirstServed [
    "The first process to run will pass straight through the gate
    while the other waits for the assert to whichRan."

	"At the same priority process, the longer waiting process should run first."

	| gate checkAssert whichRan |
	gate := Semaphore new signal.
	checkAssert := Semaphore new.

	[ gate wait. whichRan := 1. checkAssert signal ] fork.
	[ gate wait. whichRan := 2. checkAssert signal ] fork.

	checkAssert wait.
	self assert: whichRan=1 description: 'First scheduled process should run first'.
	gate signal.

	checkAssert wait.
	self assert: whichRan=2 description: 'Second scheduled process should run after'
]

{ #category : 'tests' }
ProcessTest >> testStackOverflow [

	| process interceptedError versionNumber overflowed |
	versionNumber := Smalltalk vm interpreterSourceVersion substrings.
	versionNumber first < 'v12' ifTrue: [ ^ self skip ].

	overflowed := Semaphore new.
	process := [ self recursive ] newProcess.
	process shouldOverflow: true.
	process on: Error do: [ :error |
		interceptedError := error.
		overflowed signal ].
	process resume.

	"This should overflow FAR before 1 second, independent of the architecture"
	overflowed waitTimeoutSeconds: 1.
	process suspend.

	self assert: interceptedError messageText equals: 'Stack overflow'
]

{ #category : 'tests - termination' }
ProcessTest >> testTerminateActive [

	| lastStatementEvaluated block1HasRun block2HasRun p1 p2 |
	block1HasRun := block2HasRun := lastStatementEvaluated := false.
	p1 := [
		block1HasRun := true.
		Processor activeProcess terminate.
		lastStatementEvaluated := true ] fork.

	p2 := [
		block2HasRun := true.
		Processor terminateActive.
		lastStatementEvaluated := true ] fork.

	[p1 isTerminated & p2 isTerminated] whileFalse: [ Processor yield ].

	"Expressions following terminate are never executed"
	self assert: block1HasRun.
	self assert: block2HasRun.
	self deny: lastStatementEvaluated
]

{ #category : 'tests - creation' }
ProcessTest >> testTerminateAnswersSelf [

	| process |

	"verify #terminate returns a process that is terminated"
	process := [] newProcess terminate.
	self assert: (process isKindOf: Process).
	self assert: process isTerminated.

	"verify repeating #terminate still returns a terminated process"
	process := process terminate.
	self assert: (process isKindOf: Process).
	self assert: process isTerminated
]

{ #category : 'tests - termination' }
ProcessTest >> testTerminateByThreeProcesses [

	| active |
	active := Processor activePriority.
	self
		assertTerminating: [ :unwind | [ [ Semaphore new wait ] repeat ] ensure: unwind ]
		byProcessesAt: active
		and: { active - 1. active + 1 }
]

{ #category : 'tests - termination' }
ProcessTest >> testTerminateByTwoProcesses [
	"Of the same and of different priorities"

	| active |
	active := Processor activePriority.
	{ active - 1. active. active + 1 } do: [ :first |
		{ active - 1. active. active + 1 } do: [ :second |
			self
				assertTerminating: [ :unwind | [ [ Semaphore new wait ] repeat ] ensure: unwind ]
				byProcessesAt: first
				and: { second } ] ]
]

{ #category : 'tests - termination' }
ProcessTest >> testTerminateByTwoProcessesDuringItsOwnTermination [

	self
		assertTerminating: [ :unwind |
			[ Processor activeProcess terminate ] ensure: [
				Processor activeProcess suspend.
				unwind value ] ]
		byProcessesAt: Processor activePriority
		and: { Processor activePriority }
]

{ #category : 'tests - termination' }
ProcessTest >> testTerminateByTwoProcessesDuringUnwind [

	self
		assertTerminating: [ :unwind |
			[ ] ensure: [
				Processor activeProcess suspend.
				unwind value ] ]
		byProcessesAt: Processor activePriority
		and: { Processor activePriority }
]

{ #category : 'tests - termination' }
ProcessTest >> testTerminateByTwoProcessesWhenRemovedFromItsSemaphore [

	#( false true ) do: [ :isSameSemaphore |
		self
			assertTerminatingAProcessRemovedFromItsSemaphoreWhile: [ :process | process terminate ]
			waitsForTheSameSemaphore: isSameSemaphore ]
]

{ #category : 'tests - termination' }
ProcessTest >> testTerminateByTwoProcessesWhileSuspended [

	self
		assertTerminating: [ :unwind |
			[ Processor activeProcess suspend ] ensure: [
				(Delay forMilliseconds: 10) wait.
				unwind value ] ]
		byProcessesAt: Processor activePriority
		and: { Processor activePriority }
]

{ #category : 'tests - termination' }
ProcessTest >> testTerminateByTwoProcessesWhileWaitingForCriticalSection [
	"The process waits for a mutex that it does not own, so it must not release it"

	| mutex |
	mutex := Semaphore new.
	self
		assertTerminating: [ :unwind | [ mutex critical: [ self fail ] ] ensure: unwind ]
		byProcessesAt: Processor activePriority
		and: { Processor activePriority }.
	self deny: mutex isSignaled
]

{ #category : 'tests - termination' }
ProcessTest >> testTerminateByTwoProcessesWithErrorDuringUnwind [
	"When an error is not handled, each #terminate returns and the process stays. The next #terminate ends it."

	| gate done unwound process |
	gate := Semaphore new.
	done := Semaphore new.
	unwound := 0.
	process := [
		[ [ Semaphore new wait ] ensure: [ gate wait. Error signal ] ] ensure: [ unwound := unwound + 1 ] ] newProcess.
	process errorHandler: self.
	process priority: Processor activePriority + 1; resume.

	2 timesRepeat: [ [ process terminate. done signal ] forkAt: Processor activePriority - 1 ].
	self waitForProcessesDownTo: Processor activePriority - 1.
	gate signal.
	2 timesRepeat: [ self deny: (done waitTimeoutSeconds: 2) ].
	self deny: process isTerminated.
	self assert: unwound equals: 0.

	process terminate.
	self assert: process isTerminated.
	self assert: unwound equals: 1
]

{ #category : 'tests - termination' }
ProcessTest >> testTerminateByTwoProcessesWithWarningDuringUnwind [
	"When a warning is not handled, each #terminate returns and the process stays. The next #terminate ends it."

	| gate done unwound process |
	gate := Semaphore new.
	done := Semaphore new.
	unwound := 0.
	process := [
		[ [ Semaphore new wait ] ensure: [ gate wait. Warning signal ] ] ensure: [ unwound := unwound + 1 ] ] newProcess.
	process errorHandler: self.
	process priority: Processor activePriority + 1; resume.

	2 timesRepeat: [ [ process terminate. done signal ] forkAt: Processor activePriority - 1 ].
	self waitForProcessesDownTo: Processor activePriority - 1.
	gate signal.
	2 timesRepeat: [ self deny: (done waitTimeoutSeconds: 2) ].
	self deny: process isTerminated.
	self assert: unwound equals: 0.

	process terminate.
	self assert: process isTerminated.
	self assert: unwound equals: 1
]

{ #category : 'tests - termination' }
ProcessTest >> testTerminateDoesNotWakeUpAProcessThatUnwinds [
	"A second process, of a higher priority, is preempted at each point of #terminate. There, a third one sends
	#terminate too, and the unwinding goes on and waits for a semaphore. Only #signal may wake it up."

	| point reached |
	point := 0.
	[
		| gate done unwound process terminate first second |
		point := point + 1.
		gate := Semaphore new.
		done := Semaphore new.
		unwound := 0.
		process := [ [ Semaphore new wait ] ensure: [ gate wait. unwound := unwound + 1 ] ]
			           forkAt: Processor activePriority + 1.
		terminate := [ process terminate. done signal ].
		first := terminate newProcess.
		first priority: Processor activePriority - 1.
		self deny: (self step: first toPreemption: SmallInteger maxVal).

		second := terminate newProcess.
		reached := self step: second toPreemption: point.
		terminate forkAt: first priority.
		self waitForProcessesDownTo: first priority.
		first resume.
		second resume.
		self waitForProcessesDownTo: first priority.
		self assert: unwound equals: 0.
		self assert: (gate includes: process).

		gate signal.
		3 timesRepeat: [ self deny: (done waitTimeoutSeconds: 2) ].
		self assert: process isTerminated.
		self assert: unwound equals: 1.
		reached ] whileTrue
]

{ #category : 'tests - termination' }
ProcessTest >> testTerminateInTerminate [
	"Terminating a terminator process should unwind both the terminator and its terminatee process"
	
	| terminator terminatee unwound |
	unwound := false.
	terminatee := [[Processor activeProcess suspend] ensure: [unwound := true]] fork.
	Processor yield.
	terminator := [terminatee terminate] newProcess.
	self assert: terminatee isSuspended.
	self assert: terminator isSuspended.
	"run terminator and stop inside #terminate, where terminatee is suspended and not resumed yet"
	[(InstructionStream on: terminator suspendedContext method pc: terminator suspendedContext pc) selectorToSendOrSelf = #primitiveResume]
		whileFalse: [terminator step].
	self assert: terminator isSuspended.
	terminator terminate.
	self assert: terminator isTerminated. 
	self assert: unwound
]

{ #category : 'tests - termination' }
ProcessTest >> testTerminateProcessInterruptedByAnException [
	"Another process signals an exception in the terminator at each point where it enters a method, and a handler of the
	terminator returns. This happens with BlockClosure>>#valueWithin:onTimeout:. There should be no other error."

	| point process victim done |
	point := 0.
	[
		point := point + 1.
		done := Semaphore new.
		victim := [ Semaphore new wait ] forkAt: Processor activePriority + 1.
		process := [ [ victim terminate ] on: Notification do: [ :exception | exception return ]. done signal ] newProcess.
		process priority: Processor activePriority.
		self step: process toPreemption: point ] whileTrue: [
			process signalException: Notification new.
			process resume.
			self deny: (done waitTimeoutSeconds: 2).
			victim terminate ].
	victim terminate.
	process terminate
]

{ #category : 'tests - termination' }
ProcessTest >> testTerminateProcessThatTerminatesItself [
	"From another process, at each point where it can be preempted once it has entered #ensure: (the second point)"

	| point process unwound |
	point := 1.
	[
		point := point + 1.
		unwound := 0.
		process := [
			[ Processor activeProcess terminate ] ensure: [
				[ ] ensure: [ unwound := unwound + 1 ] ] ] newProcess.
		process priority: Processor activePriority.
		self step: process toPreemption: point ] whileTrue: [
			process terminate.
			self assert: process isTerminated.
			self assert: unwound equals: 1 ].
	self assert: point > 2
]

{ #category : 'tests - termination' }
ProcessTest >> testTerminateWhenRemovedFromItsSemaphoreAndResumed [

	#( false true ) do: [ :isSameSemaphore |
		self
			assertTerminatingAProcessRemovedFromItsSemaphoreWhile: [ :process | process resume ]
			waitsForTheSameSemaphore: isSameSemaphore ]
]

{ #category : 'tests - termination' }
ProcessTest >> testTerminatingWaitingTerminatorDoesNotWakeOtherTerminatorEarly [
	"If P1 and P2 wait for X to terminate and P3 terminates P1, P2 must still wait until X finishes unwinding."

	| gate p2Done x p1 p2 |
	gate := Semaphore new.
	p2Done := false.
	x := [ [ Semaphore new wait ] ensure: [ gate wait ] ] forkAt: Processor activePriority + 1.

	p1 := [ x terminate ] forkAt: Processor activePriority - 1.
	p2 := [ x terminate. p2Done := true ] forkAt: Processor activePriority - 1.
	self waitForProcessesDownTo: Processor activePriority - 1.

	"Terminate P1 while X is still blocked in its ensure: block"
	p1 terminate.
	self waitForProcessesDownTo: Processor activePriority - 1.
	self assert: p1 isTerminated.
	self deny: p2Done.
	self deny: x isTerminated.

	"Now allow X to finish unwinding; P2 should complete"
	gate signal.
	self waitForProcessesDownTo: Processor activePriority - 1.
	self assert: x isTerminated.
	self assert: p2Done
]

{ #category : 'tests - termination' }
ProcessTest >> testTerminationShouldProceedAllEnsureBlocksIfSomeWasFailed [
"
	<expectedFailure>
		
	| ensureCalled process ensureFailure started unwindError |
	ensureFailure := Error new messageText: 'signalled inside ensure'.
	ensureCalled := false.
	started := false.
	process := [
		[
		[[started := true. 10 seconds wait]
			ensure: [ ensureFailure signal ]]
				ensure: [ ensureCalled := true ].
		] on: UnwindError do: [ :err | unwindError := err ]
	] forkAt: Processor activePriority + 1.

	""We terminate the process in backround using higher priority
	to ensure that all forked processes during the termination logic will finish before the test continue.
	The UnwindError during termination is always signalled by fork""
	[ process terminate ] forkAt: Processor activePriority + 1.
	self assert: ensureCalled.
	self assert: unwindError signalerContext sender exception equals: ensureFailure
"
]

{ #category : 'tests - termination' }
ProcessTest >> testTerminationShouldProceedEnsureBlocks [

	| ensureCalled process semaphore |
	ensureCalled := false.
	semaphore := Semaphore new.
	process := [
		[semaphore signal. [(Delay forMilliseconds: 10) wait] repeat] ensure: [ ensureCalled := true ]
	] fork.
	semaphore wait.

	process terminate.
	self assert: ensureCalled
]

{ #category : 'tests' }
ProcessTest >> testYield [

	| lowerHasRun lowerPriority same1HasRun same2HasRun |
	lowerHasRun := same1HasRun := same2HasRun := false.
	lowerPriority := Processor activeProcess priority - 10 min: 10.
	[ lowerHasRun := true ] forkAt: lowerPriority.
	[ same1HasRun := true ] fork.
	[ same2HasRun := true ] fork.

	Processor yield.

	"All processes of same priority have been given a chance to execute"
	self assert: same1HasRun.
	self assert: same2HasRun.
	self deny: lowerHasRun
]

{ #category : 'helpers' }
ProcessTest >> waitForProcessTermination: aProcess [
	aProcess priority: Processor activePriority + 1.
	[ aProcess isTerminated ] whileFalse: [ Processor yield ]
]

{ #category : 'helpers' }
ProcessTest >> waitForProcessesDownTo: aPriority [
	"Wait until the processes of aPriority and above have ended or wait for something"

	| idle |
	idle := Semaphore new.
	[ idle signal ] forkAt: aPriority - 1.
	idle wait
]
