"
I am an instance variable slot that runs a block when the class installer uses me, for the tests of the class installer:

- when it installs me in a new class (`Slot>>#installingIn:`);
- when it initializes a new instance through me (`Slot>>#initialize:`);
- when it reads the value of an instance through me (`Slot>>#read:`): the value of the block is the value read;
- when it writes the value of an instance through me (`Slot>>#write:to:`), before the write.

The blocks stand for what the code of a slot, or another process in the meantime, could do: create an instance, modify a class, signal an exception, or wait. The installer reads and writes the values of the instances through me only when my definition changes: a plain slot becomes me, or I become a plain slot.

The installer copies me into the classes it rebuilds, and the copies share my blocks.

## Implementation Notes

My blocks are not part of my definition: I do not redefine `=`, so that arming me does not look like a change of the class to the installer.

## Variables

### Instance variables

- **installAction** (`BlockClosure`): evaluated with the class I am installed in. nil when I am not armed.
- **initializeAction** (`BlockClosure`): evaluated with the instance that I initialize. nil when I am not armed.
- **readAction** (`BlockClosure`): evaluated with the instance that I read. nil when I am not armed.
- **writeAction** (`BlockClosure`): evaluated with the instance that I write. nil when I am not armed.
"
Class {
	#name : 'ShActionSlot',
	#superclass : 'InstanceVariableSlot',
	#instVars : [
		'installAction',
		'initializeAction',
		'readAction',
		'writeAction'
	],
	#category : 'Shift-ClassBuilder-Tests-Mock',
	#package : 'Shift-ClassBuilder-Tests',
	#tag : 'Mock'
}

{ #category : 'initialization' }
ShActionSlot >> initialize: anObject [

	initializeAction ifNotNil: [ :action | action value: anObject ].
	super initialize: anObject
]

{ #category : 'class building' }
ShActionSlot >> installingIn: aClass [

	installAction ifNotNil: [ :action | action value: aClass ].
	super installingIn: aClass
]

{ #category : 'meta-object-protocol' }
ShActionSlot >> read: anObject [

	readAction ifNotNil: [ :action | ^ action value: anObject ].
	^ super read: anObject
]

{ #category : 'meta-object-protocol' }
ShActionSlot >> wantsInitialization [

	^ initializeAction isNotNil
]

{ #category : 'arming' }
ShActionSlot >> whenInitializingDo: aBlock [

	initializeAction := aBlock
]

{ #category : 'arming' }
ShActionSlot >> whenInstalledDo: aBlock [

	installAction := aBlock
]

{ #category : 'arming' }
ShActionSlot >> whenReadDo: aBlock [

	readAction := aBlock
]

{ #category : 'arming' }
ShActionSlot >> whenWrittenDo: aBlock [

	writeAction := aBlock
]

{ #category : 'meta-object-protocol' }
ShActionSlot >> write: aValue to: anObject [

	writeAction ifNotNil: [ :action | action value: anObject ].
	^ super write: aValue to: anObject
]
