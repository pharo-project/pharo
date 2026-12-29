"
SUnit tests verifying Objective-C memory management and object initialization contracts in ObjCLibrary, SDLOSXPlatform, and SDLOSXPharoMenu.
"
Class {
	#name : 'SDLOSXObjCTest',
	#superclass : 'TestCase',
	#category : 'OSWindow-Tests-Tests',
	#package : 'OSWindow-Tests',
	#tag : 'Tests'
}

{ #category : 'private' }
SDLOSXObjCTest >> newMockObjCLibraryRecordingInto: logCollection [

	| mockClass |
	mockClass := ObjCLibrary newAnonymousSubclass.
	mockClass addInstVarNamed: 'events'.
	mockClass
		compile: 'events: aCollection events := aCollection';
		compile: 'lookupClass: aName ^ ''Class:'' , aName';
		compile: 'lookupSelector: aName ^ aName';
		compile: 'objc_allocateClassPairSuperclass: sup name: aName extraBytes: n
			events add: #allocClass -> aName.
			^ ExternalAddress fromAddress: 16r1000';
		compile: 'objc_registerClassPair: cls
			events add: #registerClass -> cls';
		compile: 'sendMessage: sel to: rcv
			events add: sel -> rcv.
			^ ExternalAddress fromAddress: 16r2000';
		compile: 'sendMessage: sel to: rcv with: p1
			events add: sel -> rcv.
			^ ExternalAddress fromAddress: 16r3000';
		compile: 'sendMessage: sel to: rcv with: p1 with: p2
			events add: sel -> rcv.
			^ ExternalAddress fromAddress: 16r4000'.
	^ mockClass basicNew
		instVarNamed: 'events' put: logCollection;
		yourself
]

{ #category : 'tests' }
SDLOSXObjCTest >> testAllocatePharoMenuTargetAndNewNSMenuSendInitAfterAlloc [

	| oldUnique events mockLib menuClass menu target resultMenu |
	events := OrderedCollection new.
	mockLib := self newMockObjCLibraryRecordingInto: events.
	oldUnique := ObjCLibrary instVarNamed: 'uniqueInstance'.
	menuClass := SDLOSXPharoMenu newAnonymousSubclass.
	menuClass compile: 'addCallbackForSelector: sel withBlock: blk toTargetClass: cls ^ sel'.
	[
		ObjCLibrary instVarNamed: 'uniqueInstance' put: mockLib.
		menu := menuClass new.
		resultMenu := menu newNSMenu.
		self deny: resultMenu isNull.
		self assert: (events collect: #key) asArray equals: #( 'alloc' 'init' ).

		events removeAll.
		menu allocatePharoMenuTarget.
		target := menu instVarNamed: 'pharoTargetObject'.
		self deny: target isNull.
		self
			assert: ((events select: [ :e | #( 'alloc' 'init' ) includes: e key ]) collect: #key) asArray
			equals: #( 'alloc' 'init' ) ]
		ensure: [ ObjCLibrary instVarNamed: 'uniqueInstance' put: oldUnique ]
]

{ #category : 'tests' }
SDLOSXObjCTest >> testNsStringOfUnpinsBufferAfterCall [

	| probeClass captured wasPinnedDuringCall probe |
	captured := nil.
	wasPinnedDuringCall := false.
	probeClass := ObjCLibrary newAnonymousSubclass.
	probeClass addInstVarNamed: 'onSend'.
	probeClass
		compile: 'onSend: aBlock onSend := aBlock';
		compile: 'lookupClass: aName ^ #NSString';
		compile: 'lookupSelector: aName ^ #stringWithUTF8String:';
		compile: 'sendMessage: sel to: rcv with: param
			^ onSend value: param'.
	probe := probeClass basicNew.
	probe instVarNamed: 'onSend' put: [ :param |
		captured := param.
		wasPinnedDuringCall := param isPinnedInMemory.
		#autoreleasedNSString ].

	self assert: (probe nsStringOf: 'Café') equals: #autoreleasedNSString.
	self assert: wasPinnedDuringCall.
	self assert: captured equals: 'Café' utf8Encoded , #[ 0 ].
	self deny: captured isPinnedInMemory
]

{ #category : 'tests' }
SDLOSXObjCTest >> testSDLOSXPlatformDoesNotReleaseAutoreleasedStrings [

	| oldUnique events mockLib fakeWindowClass |
	events := OrderedCollection new.
	mockLib := self newMockObjCLibraryRecordingInto: events.
	fakeWindowClass := Object newAnonymousSubclass.
	fakeWindowClass
		compile: 'backendWindow ^ self';
		compile: 'getWMInfo ^ self';
		compile: 'info ^ self';
		compile: 'cocoa ^ self';
		compile: 'window ^ self';
		compile: 'getHandle ^ ExternalAddress fromAddress: 16r5000'.
	oldUnique := ObjCLibrary instVarNamed: 'uniqueInstance'.
	[
		ObjCLibrary instVarNamed: 'uniqueInstance' put: mockLib.
		SDLOSXPlatform new allowTouchpadInertia.
		SDLOSXPlatform new afterSetWindowTitle: 'Pharo 15' onWindow: fakeWindowClass new ]
		ensure: [ ObjCLibrary instVarNamed: 'uniqueInstance' put: oldUnique ].

	self deny: (events anySatisfy: [ :assoc | assoc key = 'release' ])
]
