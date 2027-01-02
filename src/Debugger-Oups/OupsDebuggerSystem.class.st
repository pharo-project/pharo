"
I am the entry point into the **Oups** debugging tool layer.
My instances handle debug requests according to the system state and configuration:

- First, before opening a debugger, I query the current `UIManager`. If interactive debugging is not enabled, the debug request concludes there and the error is logged (_e.g._, if the system is running headless).

- Second, I collect the list of users of `TDebugger` (_i.e._, each debugger class) and I sort them based on their per-debugger user-defined priority. Then, a debugger selection strategy selects a debugger from that list to open the error.

- Finally, I ensure that the debug request is handled reliably.
If an exception is raised within the debugger system itself, or if the debugger selection strategy fails to select a debugger, then the original error is handled by the emergency evaluator.
"
Class {
	#name : 'OupsDebuggerSystem',
	#superclass : 'Object',
	#category : 'Debugger-Oups-Infrastructure',
	#package : 'Debugger-Oups',
	#tag : 'Infrastructure'
}

{ #category : 'utilities - api' }
OupsDebuggerSystem class >> closeAllDebuggers [
	TDebugger users do:[:debuggerClass| debuggerClass closeAllDebuggers]
]

{ #category : 'instance creation' }
OupsDebuggerSystem >> availableDebuggers [
	^DebuggerSettings availableDebuggers sort:[:a :b| a rank > b rank]
]

{ #category : 'helpers' }
OupsDebuggerSystem >> debuggerSelectionStrategy [

	"Returns the debugger selection strategy to be used by this DebuggerSystem. This is the value of the corresponding setting"

	^ OupsDebuggerSelectionStrategy debuggerSelectionStrategy with:
		  self availableDebuggers
]

{ #category : 'exceptions' }
OupsDebuggerSystem >> ensureExceptionIn: aDebugSession [

	aDebugSession exception ifNotNil: [ ^ self ].
	aDebugSession exception: (OupsNullException fromSignallerContext:
			 aDebugSession interruptedContext)
]

{ #category : 'error management' }
OupsDebuggerSystem >> failingSessionForRequest: aDebugRequest originalException: originalException [

	^ [
		aDebugRequest debugSession
			name: self signalDebuggerErrorMessage;
			yourself ]
		on: Error
		do: [
			[
				| context |
				context := originalException ifNotNil: [ originalException signalerContext ].
				(aDebugRequest process
					newDebugSessionNamed: self signalDebuggerErrorMessage
					startedAt: context)
					exception: originalException;
					yourself ]
				on: Error
				do: [ nil ] ]
]

{ #category : 'handle debug requests' }
OupsDebuggerSystem >> handleDebugRequest: aDebugRequest [
	"A DebugRequest has been submitted. Ask what to do to the default UIManager. Typically, the UIManager will call back my #openDebuggerOnRequest: method to open a debugger"

	[ self openDebuggerOnRequest: aDebugRequest ]
		on: Error
		do: [ :error |
			[ self signalDebuggerError: error forRequest: aDebugRequest ]
				ensure: [ self suspendDebuggedProcess: aDebugRequest ] ]
]

{ #category : 'handle debug requests' }
OupsDebuggerSystem >> handleWarningDebugRequest: aWarningDebugRequest [

	"A WarningDebugRequest has been submitted. Ask what to do to the default UIManager. Typically, the UIManager will call back my #openDebuggerOnRequest: method to open a debugger"

	[
	ErrorHandler default handleWarningDebugRequest: aWarningDebugRequest fromDebuggerSystem: self ]
		on: Error
		do: [ :error |
			[ self signalDebuggerError: error forRequest: aWarningDebugRequest ]
				ensure: [
					self isInteractive
						ifTrue: [ self suspendDebuggedProcess: aWarningDebugRequest ] ] ]
]

{ #category : 'testing' }
OupsDebuggerSystem >> isInteractive [

	^ SmalltalkImage current isInteractive
]

{ #category : 'error management' }
OupsDebuggerSystem >> logEmergencyError: anError forSession: failingSession [

	anError ifNil: [ ^ self ].
	failingSession
		ifNotNil: [ failingSession signalDebuggerError: anError ]
		ifNil: [ DebuggerEmergencyLogger new logError: anError forSession: nil ]
]

{ #category : 'open debugger' }
OupsDebuggerSystem >> openDebuggerOnRequest: aDebugRequest [
	"Prepare the opening of a debugger, and delegate the debugger selection and opening to a strategy"

	<debuggerCompleteToSender>
	aDebugRequest debugSession logStackToFileIfNeeded.
	self performPreDebugActionsIn: aDebugRequest.
	self ensureExceptionIn: aDebugRequest debugSession.
	self debuggerSelectionStrategy openDebuggerForSession: aDebugRequest debugSession.
	self suspendDebuggedProcess: aDebugRequest
]

{ #category : 'helpers' }
OupsDebuggerSystem >> performPreDebugActionsIn: aDebugRequest [

	"Get the preDebug actions stored in aDebugRequest. Applies them to the debugSession held by aDebugRequest"

	aDebugRequest computePreDebugActions.
	aDebugRequest preDebugActions do: [ :preDebugAction |
		preDebugAction value: aDebugRequest debugSession ]
]

{ #category : 'error management' }
OupsDebuggerSystem >> signalDebuggerError: aDebugRequest [

	self signalDebuggerError: nil forRequest: aDebugRequest
]

{ #category : 'error management' }
OupsDebuggerSystem >> signalDebuggerError: anError forRequest: aDebugRequest [

	| failingSession originalException |
	originalException := [ aDebugRequest exception ] on: Error do: [ nil ].
	failingSession := self
		failingSessionForRequest: aDebugRequest
		originalException: originalException.
	anError == originalException ifFalse: [
		self logEmergencyError: anError forSession: failingSession ].
	self logEmergencyError: originalException forSession: failingSession
]

{ #category : 'error management' }
OupsDebuggerSystem >> signalDebuggerErrorMessage [
	^ 'DebuggerSystem failure'
]

{ #category : 'helpers' }
OupsDebuggerSystem >> suspendDebuggedProcess: aDebugRequest [
	| process manager |
	process := aDebugRequest process.
	manager := self uiManager.
	manager uiProcess == process ifTrue: [ manager spawnNewProcess ].
	process suspend
]

{ #category : 'accessing' }
OupsDebuggerSystem >> uiManager [

	^ UIManager default
]

{ #category : 'open debugger' }
OupsDebuggerSystem >> warningRequest: aDebugRequest withErrorHandler: errorHandler [

	errorHandler handleWarning: aDebugRequest exception
]
