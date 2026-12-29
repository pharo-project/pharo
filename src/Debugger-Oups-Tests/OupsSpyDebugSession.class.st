"
I am a spy subclass of `DebugSession` used in `OupsDebuggerSystemTest` to record errors forwarded to `#signalDebuggerError:` without writing to `PharoDebug.log`.
"
Class {
	#name : 'OupsSpyDebugSession',
	#superclass : 'DebugSession',
	#instVars : [
		'loggedErrors'
	],
	#category : 'Debugger-Oups-Tests-Utils',
	#package : 'Debugger-Oups-Tests',
	#tag : 'Utils'
}

{ #category : 'logging' }
OupsSpyDebugSession >> logStackToFileIfNeeded [
	"Avoid writing to PharoDebug.log during unit tests"
]

{ #category : 'accessing' }
OupsSpyDebugSession >> loggedErrors [
	^ loggedErrors ifNil: [ loggedErrors := OrderedCollection new ]
]

{ #category : 'logging' }
OupsSpyDebugSession >> signalDebuggerError: anError [
	self loggedErrors add: anError
]
