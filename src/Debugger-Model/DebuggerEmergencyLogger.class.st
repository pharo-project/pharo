"
I am a simple logger dedicated to handle errors that could not be handled by any other tool in the system.

I log this error by:
- informing you that this error could not be handled
- using the `Smalltalk` log api to write in the _PharoDebug.log_ file

"
Class {
	#name : 'DebuggerEmergencyLogger',
	#superclass : 'Object',
	#category : 'Debugger-Model-Core',
	#package : 'Debugger-Model',
	#tag : 'Core'
}

{ #category : 'private' }
DebuggerEmergencyLogger >> contextToLogError: anError forSession: aDebugSession [

	| errorContext |
	errorContext := [ anError signalerContext ] on: Error do: [ nil ].
	aDebugSession ifNil: [ ^ errorContext ifNil: [ thisContext ] ].
	^ (aDebugSession exception == anError or: [ errorContext isNil ])
		ifTrue: [ aDebugSession interruptedContext ]
		ifFalse: [ errorContext ]
]

{ #category : 'api' }
DebuggerEmergencyLogger >> debugError: anError fromSession: aDebugSession [

	self logError: anError forSession: aDebugSession
]

{ #category : 'api' }
DebuggerEmergencyLogger >> logError: anError forSession: aDebugSession [

	| errDescription |
	errDescription := [ anError description ]
		                  on: Error
		                  do: [ 'a ' , anError class printString ].

	[
	Smalltalk
		logError: errDescription asString
		inContext: (self contextToLogError: anError forSession: aDebugSession) ]
		on: Error
		do: [ :err |
			| logFailureDescription |
			logFailureDescription := [ err description ]
				                         on: Error
				                         do: [ 'a ' , err class printString ].
			InformativeNotification signal: (String streamContents: [ :str |
					 str << 'Cannot log error:'.
					 str space.
					 str << errDescription asString.
					 str space.
					 str << 'due to error:'.
					 str space.
					 str << logFailureDescription asString ]) ]
]
