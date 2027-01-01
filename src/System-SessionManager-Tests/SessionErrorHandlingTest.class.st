"
SUnit tests for session error handling
"
Class {
	#name : 'SessionErrorHandlingTest',
	#superclass : 'TestCase',
	#instVars : [
		'manager',
		'session'
	],
	#category : 'System-SessionManager-Tests',
	#package : 'System-SessionManager-Tests'
}

{ #category : 'utilities' }
SessionErrorHandlingTest >> newTestSessionfor: aManager [

	^ TestWorkingSession new
		  manager: aManager;
		  yourself
]

{ #category : 'running' }
SessionErrorHandlingTest >> setUp [
	super setUp.
	manager := SessionManager new.
	session := self newTestSessionfor: manager.
	manager installSession: session
]

{ #category : 'tests' }
SessionErrorHandlingTest >> testDeferredStartupActionsRunWhenSnapshotFails [
	"A snapshot stops what the session runs, such as servers, and its startup restarts some of them in deferred actions: they run even when the image file could not be written, and the error still reaches the caller."

	| failingManager restarted |
	failingManager := TestFailingSnapshotSessionManager new.
	restarted := false.
	failingManager register:
		(TestSessionHandler onStartup: [ failingManager currentSession addDeferredStartupAction: [ restarted := true ] ]).

	self should: [ failingManager snapshot: true andQuit: false ] raise: UnhandledError.
	self assert: restarted
]

{ #category : 'tests' }
SessionErrorHandlingTest >> testErrorCaughtAndDefferedIfExceptionSignaledAtStartupWhenStartupUiManagerActive [

	<haltOrBreakpointForTesting>
	| finished startupProcess error |
	finished := Semaphore new.
	startupProcess := [
		                  [
			                  manager register: (TestSessionHandler onStartup: [ Halt now ]).
			                  session start: false ]
			                  on: Error
			                  do: [ :e | error := e ].
		                  finished signal ] newProcess.
	session errorHandler: (TestSessionManagerErrorHandler new sessionManager: manager).

	startupProcess resume.
	finished wait.

	self assert: error isNil.
	self assert: (session instVarNamed: 'deferredStartupActions') size equals: 1
]

{ #category : 'tests' }
SessionErrorHandlingTest >> testErrorCaughtIfExceptionSignaledAtShutdownWhenDefaultUiManagerActive [
	"session errorHandler will be TestWorkingSession that will register caught errors"

	<haltOrBreakpointForTesting>
	manager register: (TestSessionHandler onShutdown: [ Halt now ]).

	"ensure error handled"
	self shouldnt: [ session stop: false ] raise: Halt.
	self assert: session errorHandler errors size equals: 1.

	"ensure no deferred actions"
	self assertEmpty: (session instVarNamed: 'deferredStartupActions')
]

{ #category : 'tests' }
SessionErrorHandlingTest >> testErrorHandledIfExceptionSignaledAtShutdownWhenStartupUiManagerActive [

	<haltOrBreakpointForTesting>
	manager register: (TestSessionHandler onShutdown: [ ZeroDivide signal ]).
	session errorHandler: (TestSessionManagerErrorHandler new sessionManager: manager).

	self shouldnt: [ session stop: false ] raise: ZeroDivide.
	self assert: (session instVarNamed: 'deferredStartupActions') size equals: 1
]

{ #category : 'tests' }
SessionErrorHandlingTest >> testErrorHandledIfExceptionSignaledAtStartupWhenDefaultUiManagerActive [
	"session errorHandler will be TestWorkingSession that will register caught errors"

	<haltOrBreakpointForTesting>
	manager register: (TestSessionHandler onStartup: [ Halt now ]).

	"ensure error handled"
	self shouldnt: [ session start: false ] raise: Halt.
	self assert: session errorHandler errors size equals: 1.

	"ensure no deferred actions"
	self assertEmpty: (session instVarNamed: 'deferredStartupActions')
]
