Class {
	#name : 'OupsDebuggerSystemTest',
	#superclass : 'TestCase',
	#instVars : [
		'debuggerSystem'
	],
	#category : 'Debugger-Oups-Tests-Tests - infrastructure',
	#package : 'Debugger-Oups-Tests',
	#tag : 'Tests - infrastructure'
}

{ #category : 'tests' }
OupsDebuggerSystemTest >> createDummyDebugRequest [
	| exception |
	[ Exception signal ] on: Exception do: [ :e | exception := e ].
	^ OupsDummyDebugRequest newForException: exception
]

{ #category : 'running' }
OupsDebuggerSystemTest >> setUp [
	super setUp.
	debuggerSystem := OupsDummyDebuggerSystem new.
	('Running: ' , testSelector asString , ' from ' , self class name) traceNewLine.
]

{ #category : 'tests' }
OupsDebuggerSystemTest >> testAvailableDebuggers [
	"Tests that DebuggerSystem>>#availableDebuggers returns a list"
	self assert: debuggerSystem availableDebuggers isSequenceable
]

{ #category : 'tests' }
OupsDebuggerSystemTest >> testDebuggerEmergencyLoggerGuardsErrorDescriptionInFallback [
	| toxicError brokenSession notifications session origErr debuggerErr logger |
	toxicError := (Error newAnonymousSubclass
		compile: 'description Error signal: ''broken description''';
		yourself) new.
	brokenSession := (Object newAnonymousSubclass
		compile: 'exception ^ nil';
		compile: 'interruptedContext Error signal: ''broken context''';
		yourself) new.
	notifications := OrderedCollection new.
	[ DebuggerEmergencyLogger new logError: toxicError forSession: brokenSession ]
		on: InformativeNotification
		do: [ :notif |
			notifications add: notif messageText.
			notif resume ].
	self assert: notifications size equals: 1.
	self assert: (notifications first beginsWith: 'Cannot log error:').

	"Verify that a secondary debugger crash error uses its own signalerContext rather than the debugged session's interruptedContext"
	origErr := Error new.
	session := (DebugSession
		named: 'orig'
		on: Processor activeProcess
		startedAt: thisContext)
		exception: origErr;
		yourself.
	logger := DebuggerEmergencyLogger new.
	self
		assert: (logger contextToLogError: origErr forSession: session)
		identicalTo: thisContext.
	self deny: (logger contextToLogError: origErr forSession: nil) isNil.
	[ Error signal: 'debugger crash' ]
		on: Error
		do: [ :e |
			debuggerErr := e.
			self deny: e signalerContext isNil.
			self
				assert: (logger contextToLogError: debuggerErr forSession: session)
				identicalTo: e signalerContext ]
]

{ #category : 'tests' }
OupsDebuggerSystemTest >> testEnsureExceptionIn [
	|session|
	session := DebugSession new process: nil context: OupsDummyDebugger new.
	OupsDebuggerSystem basicNew ensureExceptionIn: session.
	self assert: session exception isNotNil.
	self assert: session exception class equals: OupsNullException.

	session := DebugSession new exception: #tag.
	OupsDebuggerSystem basicNew ensureExceptionIn: session.
	self assert: session exception equals: #tag
]

{ #category : 'tests' }
OupsDebuggerSystemTest >> testHandleDebugRequest [
	"Tests that a DebuggerSystem tasked to handle a DebugRequest calls the #handleDebugRequest: of its uiManager with that DebugRequest"
	| debugRequest |
	debugRequest := self createDummyDebugRequest.
	self assert: debuggerSystem callsToHandleDebugRequest equals: 0.
	debuggerSystem handleDebugRequest: debugRequest.
	self assert: debuggerSystem callsToHandleDebugRequest equals: 1.
	self assert: debuggerSystem debugRequestSentToHandleDebugRequest identicalTo: debugRequest
]

{ #category : 'tests' }
OupsDebuggerSystemTest >> testHandleDebugRequestOnDebuggerErrorLogsAndSuspendsProcess [
	| resumedAfterFault worker notifications system session origErr |
	resumedAfterFault := false.
	session := nil.
	origErr := nil.
	notifications := OrderedCollection new.
	system := (OupsDebuggerSystem newAnonymousSubclass
		compile: 'openDebuggerOnRequest: aDebugRequest Error signal: ''Simulated debugger crash''';
		yourself) new.

	worker := [
		| request |
		origErr := Error new messageText: 'Original worker fault'; yourself.
		request := OupsDebugRequest newForException: origErr.
		session := (OupsSpyDebugSession
			named: 'test'
			on: Processor activeProcess
			startedAt: thisContext)
			exception: origErr;
			yourself.
		request instVarNamed: #debugSession put: session.
		[ system handleDebugRequest: request ]
			on: InformativeNotification
			do: [ :n |
				notifications add: n messageText.
				n resume ].
		resumedAfterFault := true ] newProcess.
	[
		worker priority: Processor activePriority - 1.
		worker resume.
		self waitUntilSuspended: worker.
		self assert: worker isSuspended.
		self deny: resumedAfterFault.
		self deny: (notifications includes: 'failingSession signalDebuggerError: aDebugRequest exception').
		self assert: session loggedErrors size equals: 2.
		self assert: session loggedErrors first messageText equals: 'Simulated debugger crash'.
		self assert: session loggedErrors second identicalTo: origErr ]
		ensure: [ worker terminate ]
]

{ #category : 'tests' }
OupsDebuggerSystemTest >> testHandleDebugRequestSurvivesToxicExceptionDescriptionAndSuspends [
	| resumedAfterFault uncaughtError worker toxicClass system |
	resumedAfterFault := false.
	uncaughtError := nil.
	toxicClass := Error newAnonymousSubclass
		compile: 'description Error signal: ''Broken exception description''';
		yourself.
	system := OupsDebuggerSystem new.

	worker := [
		| request |
		request := OupsDebugRequest newForException: toxicClass new.
		[ system handleDebugRequest: request ]
			on: Error
			do: [ :err | uncaughtError := err ].
		resumedAfterFault := true ] newProcess.
	[
		worker priority: Processor activePriority - 1.
		worker resume.
		self waitUntilSuspended: worker.
		self assert: uncaughtError isNil.
		self deny: worker isTerminated.
		self assert: worker isSuspended.
		self deny: resumedAfterFault ]
		ensure: [ worker terminate ]
]

{ #category : 'tests' }
OupsDebuggerSystemTest >> testHandleWarningDebugRequest [
	"Tests that a DebuggerSystem tasked to handle a WarningDebugRequest calls the #handleWarningDebugRequest: of its uiManager with that DebugRequest"
	| debugRequest |
	debugRequest := self createDummyDebugRequest.
	self assert: debuggerSystem callsToHandleDebugRequest equals: 0.
	debuggerSystem handleWarningDebugRequest: debugRequest.
	self assert: debuggerSystem callsToHandleDebugRequest equals: 1.
	self assert: debuggerSystem debugRequestSentToHandleDebugRequest identicalTo: debugRequest
]

{ #category : 'tests' }
OupsDebuggerSystemTest >> testHandleWarningDebugRequestDoesNotSuspendInNonInteractiveMode [
	| completed worker system session warning |
	completed := Semaphore new.
	system := (OupsDebuggerSystem newAnonymousSubclass
		compile: 'isInteractive ^ false';
		compile: 'warningRequest: aRequest withErrorHandler: aHandler Error signal: ''Warning log failure''';
		compile: 'openDebuggerOnRequest: aRequest Error signal: ''Warning log failure''';
		yourself) new.
	worker := [
		| request |
		warning := Warning new messageText: 'Headless warning'; yourself.
		request := OupsWarningRequest newForException: warning.
		session := (OupsSpyDebugSession
			named: 'warn'
			on: Processor activeProcess
			startedAt: thisContext)
			exception: warning;
			yourself.
		request instVarNamed: #debugSession put: session.
		system handleWarningDebugRequest: request.
		completed signal ] newProcess.
	[
		worker priority: Processor activePriority - 1.
		worker resume.
		self deny: (completed waitTimeoutMilliseconds: 500).
		self assert: session loggedErrors size equals: 2 ]
		ensure: [ worker terminate ]
]

{ #category : 'tests' }
OupsDebuggerSystemTest >> testPreDebugActionExecuted [
	"Test that a DebuggerSystem opening a DebugRequest with a pre-debug action will execute it exactly once"
	| debugRequest |
	debugRequest := self createDummyDebugRequest.
	self assert: debugRequest dummyPreDebugActionExecutedCount equals: 0.
	debuggerSystem openDebuggerOnRequest: debugRequest.
	self assert: debugRequest dummyPreDebugActionExecutedCount equals: 1
]

{ #category : 'tests' }
OupsDebuggerSystemTest >> testSignalDebuggerErrorInvokesSessionEmergencyLogging [
	| debugRequest spySession notifications |
	debugRequest := self createDummyDebugRequest.
	spySession := (OupsSpyDebugSession
		named: 'initial'
		on: Processor activeProcess
		startedAt: thisContext)
		exception: debugRequest exception;
		yourself.
	debugRequest instVarNamed: #debugSession put: spySession.
	notifications := OrderedCollection new.
	[ OupsDebuggerSystem new signalDebuggerError: debugRequest ]
		on: InformativeNotification
		do: [ :n |
			notifications add: n messageText.
			n resume ].
	self deny: (notifications includes: 'failingSession signalDebuggerError: aDebugRequest exception').
	self assert: spySession name equals: OupsDebuggerSystem new signalDebuggerErrorMessage.
	self assert: (spySession loggedErrors includes: debugRequest exception)
]

{ #category : 'tests' }
OupsDebuggerSystemTest >> testSuspendDebuggedProcessRespawnsUIProcessWhenFaultingProcessIsUI [
	| spawned worker mockManager system request |
	spawned := 0.
	worker := [ (Delay forSeconds: 5) wait ] newProcess.
	mockManager := (Object newAnonymousSubclass
		addInstVarNamed: 'uiProc';
		addInstVarNamed: 'onSpawn';
		compile: 'uiProcess ^ uiProc';
		compile: 'spawnNewProcess onSpawn value';
		yourself) new.
	mockManager
		instVarNamed: 'uiProc' put: worker;
		instVarNamed: 'onSpawn' put: [ spawned := spawned + 1 ].
	system := (OupsDebuggerSystem newAnonymousSubclass
		addInstVarNamed: 'mgr';
		compile: 'uiManager ^ mgr';
		yourself) new
		instVarNamed: 'mgr' put: mockManager;
		yourself.
	request := (OupsDebugRequest newForContext: ([ ] asContext))
		process: worker;
		yourself.
	[
		worker priority: Processor activePriority - 1.
		worker resume.
		system suspendDebuggedProcess: request.
		self assert: spawned equals: 1.
		self assert: worker isSuspended ]
		ensure: [ worker terminate ]
]

{ #category : 'private' }
OupsDebuggerSystemTest >> waitUntilSuspended: aProcess [
	| deadline |
	deadline := DelayMicrosecondTicker new nowTick + 1000000.
	[ aProcess isSuspended or: [ aProcess isTerminated or: [ DelayMicrosecondTicker new nowTick >= deadline ] ] ]
		whileFalse: [ (Delay forMilliseconds: 5) wait ]
]
