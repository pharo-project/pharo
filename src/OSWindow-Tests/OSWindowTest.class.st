"
An OSWindowTest is a test class for testing the behavior of OSWindow
"
Class {
	#name : 'OSWindowTest',
	#superclass : 'TestCase',
	#category : 'OSWindow-Tests-Tests',
	#package : 'OSWindow-Tests',
	#tag : 'Tests'
}

{ #category : 'tests' }
OSWindowTest >> testCreatingWindow [

	| window attributes |
	attributes := OSWindowAttributes new.
	attributes preferableDriver: OSNullWindowDriver new.
	window := OSWindow createWithAttributes: attributes.

	self assert: (window isValid)
]

{ #category : 'tests' }
OSWindowTest >> testDefaultDriverAllWindowsIsEmpty [

	self assertEmpty: OSWindowDriver allWindows.
	self assertEmpty: OSNullWindowDriver allWindows
]

{ #category : 'tests' }
OSWindowTest >> testNewWindowDefaults [
	| window |
	window := OSWindow newWithNullDriver.

	[ self assert: window isValid.
	self assert: window extent equals: OSWindowAttributes defaultExtent ]
		ensure: [ window destroy ]
]

{ #category : 'tests' }
OSWindowTest >> testSDL2BackendWindowIsValidWhenHandleIsNil [

	self deny: OSSDL2BackendWindow basicNew isValid
]

{ #category : 'tests' }
OSWindowTest >> testSettingUpWindow [

	| window |

	window := OSWindow newWithNullDriver.

	[ window extent: 150@150.
		self assert: window extent equals: (150@150).
		self assert: (window isValid).
		self assert: (window isTextInputActive not)
	] ensure: [ window destroy ].

	self deny: window isValid
]

{ #category : 'tests' }
OSWindowTest >> testTitle [

	| window |
	window := OSWindow createWithAttributes: (OSWindowAttributes newWithNullDriver
			           title: 'my title';
			           yourself).

	[ self assert: window title equals: 'my title' ] ensure: [ window destroy ]
]

{ #category : 'tests' }
OSWindowTest >> testTraceEvents [
	"We do not trace events by default"

	self deny: (OSWindow readClassVariableNamed: #TraceEvents)
]

{ #category : 'tests' }
OSWindowTest >> testUpdateToNewResolutionWithNilRenderer [

	| backendWindow |
	backendWindow := OSSDL2BackendWindow new.
	self shouldnt: [ backendWindow updateToNewResolution ] raise: MessageNotUnderstood
]
