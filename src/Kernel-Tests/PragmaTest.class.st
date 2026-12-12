"
SUnit tests for Pragma class
"
Class {
	#name : 'PragmaTest',
	#superclass : 'TestCase',
	#instVars : [
		'atPragma',
		'anotherAtPragma',
		'yetAnotherAtPragma',
		'atPutPragma'
	],
	#category : 'Kernel-Tests-Pragmas',
	#package : 'Kernel-Tests',
	#tag : 'Pragmas'
}

{ #category : 'helpers' }
PragmaTest >> methodWithPragma [
	<testPragmaArg1: #toto arg2: 2 arg3: true>
]

{ #category : 'running' }
PragmaTest >> setUp [
	super setUp.
	atPragma := Pragma for: (Object methodDict at: #at:) selector: #primitive: arguments: (Array with: 60).
	anotherAtPragma := Pragma for: (Object methodDict at: #at:) selector: #primitive: arguments: (Array with: 60).
	yetAnotherAtPragma := Pragma for: (Object methodDict at: #at:) selector: #primitive: arguments: (Array with: 60).
	atPutPragma := Pragma for: (Object methodDict at: #at:) selector: #primitive: arguments: (Array with: 61)
]

{ #category : 'tests - cache' }
PragmaTest >> testAllNamed [
	self assert: ((Pragma allNamed: #primitive:) first selector) equals: #primitive:.
	"does it work when asking for a non existing Pragma?"
	self assert: (Pragma allNamed: #nonExistingPragma) isEmpty
]

{ #category : 'tests - cache' }
PragmaTest >> testAllNamedObsolete [
	"We test that the cache query never returns Pragmas from Obsolete classes"
	
	| classForTesting |
	
	classForTesting := self class classInstaller make: [ :builder | 
			builder 
				superclass: Object;
				name: #MyPragmaCacheTestClass
			 ].
	
	classForTesting compile: 'methodWithPraga <myPragmaCacheTestPragma>'.
	
	self deny: (Pragma allNamed: #myPragmaCacheTestPragma) isEmpty.

	classForTesting removeFromSystem.
	
	self assert: (Pragma allNamed: #myPragmaCacheTestPragma) isEmpty
]

{ #category : 'tests' }
PragmaTest >> testArgumentAt [
	| pragma |
	pragma := (self class >> #methodWithPragma) pragmas anyOne.
	self assert: (pragma argumentAt: 1) equals: #toto.
	self assert: (pragma argumentAt: 2) equals: 2.
	self assert: (pragma argumentAt: 3)
]

{ #category : 'tests' }
PragmaTest >> testArgumentNamed [
	| pragma |
	pragma := (self class >> #methodWithPragma) pragmas anyOne.
	self assert: (pragma argumentNamed: #testPragmaArg1) equals: #toto.
	self assert: (pragma argumentNamed: #arg2) equals: 2.
	self assert: (pragma argumentNamed: #arg3).
	self should: [ pragma argumentNamed: #nonExisting ] raise: Error
]

{ #category : 'tests' }
PragmaTest >> testArgumentNamedIfNone [
	| pragma |
	pragma := (self class >> #methodWithPragma) pragmas anyOne.
	self assert: (pragma argumentNamed: #arg3 ifNone: [ false ]).
	self deny: (pragma argumentNamed: #nonExisting ifNone: [ false ])
]

{ #category : 'tests' }
PragmaTest >> testCopy [
	| copy |
	copy := atPragma copy.

	self deny: atPragma identicalTo: copy.
	self assert: atPragma method identicalTo: copy method.
	self assert: atPragma selector identicalTo: copy selector.
	self assert: atPragma arguments identicalTo: copy arguments
]

{ #category : 'tests' }
PragmaTest >> testEqual [
	self assert: atPragma equals: atPragma.
	self assert: atPragma equals: anotherAtPragma.
	self assert: anotherAtPragma equals: atPragma.
	self assert: atPragma equals: anotherAtPragma.
	self assert: anotherAtPragma equals: yetAnotherAtPragma.
	self assert: yetAnotherAtPragma equals: atPragma.

	self deny: atPragma equals: atPutPragma
]

{ #category : 'tests' }
PragmaTest >> testHash [
	self assert: atPragma hash equals: atPragma hash.
	self assert: atPragma hash equals: anotherAtPragma hash.
	self assert: anotherAtPragma hash equals: atPragma hash.
	self assert: atPragma hash equals: anotherAtPragma hash.
	self assert: anotherAtPragma hash equals: yetAnotherAtPragma hash.
	self assert: yetAnotherAtPragma hash equals: atPragma hash
]

{ #category : 'tests - cache' }
PragmaTest >> testPragmaAddingProperty [
	self assert: (Pragma allNamed: #testPragmaArg1:arg2:arg3:) isNotEmpty.
	(self class>>#methodWithPragma) propertyAt: #hello put: #something.
	Smalltalk garbageCollect.
	self assert: (Pragma allNamed: #testPragmaArg1:arg2:arg3:) isNotEmpty.
]

{ #category : 'tests - cache' }
PragmaTest >> testRecompile [
	self assert: (Pragma allNamed: #testPragmaArg1:arg2:arg3:) isNotEmpty.
	self class compile: 'methodWithPragma
	<testPragmaArg1: #toto arg2: 2 arg3: true>' classified: 'helpers'.
	Smalltalk garbageCollect.
	self assert: (Pragma allNamed: #testPragmaArg1:arg2:arg3:) isNotEmpty.
]

{ #category : 'tests - cache' }
PragmaTest >> testall [
	self assert: Pragma all first class equals: Pragma
]
