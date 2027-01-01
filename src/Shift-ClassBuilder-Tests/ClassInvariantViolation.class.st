"
I am a broken invariant of a class, found by a `ClassInvariantChecker`: the class or metaclass that breaks it, the name of the invariant, and what is wrong.

Tests read my `invariant` to know what broke, and print me in their failure messages.

## Variables

### Instance variables

- **behavior** (`Behavior`): the class, metaclass or trait that breaks the invariant.
- **invariant** (`Symbol`): the name of the invariant, as the comment of `ClassInvariantChecker` lists them.
- **description** (`String`): what is wrong, in one sentence.
"
Class {
	#name : 'ClassInvariantViolation',
	#superclass : 'Object',
	#instVars : [
		'behavior',
		'invariant',
		'description'
	],
	#category : 'Shift-ClassBuilder-Tests-Invariants',
	#package : 'Shift-ClassBuilder-Tests',
	#tag : 'Invariants'
}

{ #category : 'instance creation' }
ClassInvariantViolation class >> behavior: aBehavior invariant: aSymbol description: aString [

	^ self new
		  behavior: aBehavior;
		  invariant: aSymbol;
		  description: aString;
		  yourself
]

{ #category : 'accessing' }
ClassInvariantViolation >> behavior [

	^ behavior
]

{ #category : 'accessing' }
ClassInvariantViolation >> behavior: aBehavior [

	behavior := aBehavior
]

{ #category : 'accessing' }
ClassInvariantViolation >> description [

	^ description
]

{ #category : 'accessing' }
ClassInvariantViolation >> description: aString [

	description := aString
]

{ #category : 'accessing' }
ClassInvariantViolation >> invariant [

	^ invariant
]

{ #category : 'accessing' }
ClassInvariantViolation >> invariant: aSymbol [

	invariant := aSymbol
]

{ #category : 'printing' }
ClassInvariantViolation >> printOn: aStream [

	aStream
		print: behavior;
		nextPutAll: ' breaks ';
		nextPutAll: invariant;
		nextPutAll: ': ';
		nextPutAll: description
]
