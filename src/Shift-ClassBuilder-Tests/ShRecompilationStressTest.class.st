"
I modify copies of real classes of the image at random, and check after each modification that every method is the one that a compilation of its source gives (`ShRecompilationOracle`).

The copies have the same slots, by name, and the same methods, compiled from the source of the real ones. The methods that do not compile in a copy, because they use a class variable of the original for example, are kept with undeclared variables or as faulty methods.

The modifications add, remove, rename and swap slots, class-side slots and class variables, or change their kind. A new variable has a kind chosen at random, such as `ComputedSlot` or `LazyClassVariable`, and methods that use it in the class and in a subclass. A new class variable can hide a global that the methods use.

The test runs a few seeds, to stay fast: a fault is seen by some of the seeds only. When the recompilation changes, run some hundreds of them with `#modify:timesWithSeed:`.

## Variables

### Instance variables

- **copies** (`OrderedCollection` of `Class`): the copies of the classes of the image, each after its superclass.
- **random** (`Random`): chooses the modifications.
- **nameCount** (`Integer`): numbers the names of the new variables.
"
Class {
	#name : 'ShRecompilationStressTest',
	#superclass : 'ShClassModificationTest',
	#instVars : [
		'copies',
		'random',
		'nameCount'
	],
	#category : 'Shift-ClassBuilder-Tests-Recompilation',
	#package : 'Shift-ClassBuilder-Tests',
	#tag : 'Recompilation'
}

{ #category : 'modifying' }
ShRecompilationStressTest >> change: variables with: aBlock [
	"Answer copies of the variables with one change: one that aBlock creates for a name is added, or one is removed, renamed, swapped or most often gets another kind. Sometimes nothing changes"

	| changed index |
	changed := variables collect: [ :variable | variable copy ] as: OrderedCollection.
	index := random nextInteger: changed size + 1.
	(changed isEmpty or: [ random next < 0.3 ]) ifTrue: [
		changed add: (aBlock value: self newName) beforeIndex: index.
		^ changed ].

	index := index min: changed size.
	(random nextInteger: 8)
		caseOf: {
				([ 1 ] -> [ changed removeAt: index ]).
				([ 2 ] -> [ changed at: index put: (aBlock value: self newName) ]).
				([ 3 ] -> [ changed swap: index with: (random nextInteger: changed size) ]).
				([ 4 ] -> [  ]) }
		otherwise: [ changed at: index put: (aBlock value: (changed at: index) name) ].
	^ changed
]

{ #category : 'modifying' }
ShRecompilationStressTest >> compileUsersOf: variables in: aBehavior [
	"Methods that use the variables, so that the next changes of the variables change a method. Some write them after many literals: the bytecodes before have extensions. The class installer replaces a class variable before it rebuilds the subclasses: their methods see another version of it"

	(aBehavior withAllSubclasses first: (aBehavior withAllSubclasses size min: 2)) do: [ :behavior |
		variables do: [ :variable |
			classFactory
				silentlyCompile: ((#( 'use{1} ^ {1} := {1}' 'use{1} {2} ^ {1} := self printString' ) atRandom: random) format: {
						 variable name.
						 self sourceWithManyLiterals })
				in: behavior ] ]
]

{ #category : 'copying' }
ShRecompilationStressTest >> copy: aNumber classesOf: aRootClass [
	"Copy aRootClass and its subclasses with a fixed layout, breadth first, until there are aNumber copies"

	| originals copyByOriginal |
	originals := OrderedCollection with: aRootClass.
	copyByOriginal := IdentityDictionary new.
	[ originals isNotEmpty and: [ copies size < aNumber ] ] whileTrue: [
		| original |
		original := originals removeFirst.
		copyByOriginal at: original put: (self copyClass: original superclass: (copyByOriginal at: original superclass ifAbsent: [ original superclass ])).
		originals addAll: (original subclasses select: [ :subclass | subclass isFixed ]) ]
]

{ #category : 'copying' }
ShRecompilationStressTest >> copyClass: anOriginal superclass: aSuperclass [

	| copy |
	copy := classFactory make: [ :builder |
		        builder
			        superclass: aSuperclass;
			        slots: (anOriginal slots collect: [ :slot | slot name ]) ].
	copies add: copy.
	classFactory silentlyDo: [
		self copyMethodsOf: anOriginal to: copy.
		self copyMethodsOf: anOriginal classSide to: copy classSide ].
	^ copy
]

{ #category : 'copying' }
ShRecompilationStressTest >> copyMethodsOf: anOriginalBehavior to: aBehavior [
	"In one protocol: an extension protocol would add the methods of the copies to other packages"

	anOriginalBehavior localSelectors do: [ :selector |
		| method |
		method := anOriginalBehavior compiledMethodAt: selector.
		aBehavior compiler
			source: method sourceCode;
			class: aBehavior;
			permitUndeclared: true;
			permitFaulty: true;
			protocol: #copied;
			install ]
]

{ #category : 'modifying' }
ShRecompilationStressTest >> modify: aClass [
	"One class definition with all the changes: installing it takes most of the time"

	| oldNames slots classSlots classVariables isNew |
	oldNames := { aClass slots. aClass class slots. aClass classVariables } flatCollect: [ :variables | variables collect: [ :variable | variable name ] ].
	slots := self change: aClass slots with: [ :name | self newSlotNamed: name ].
	classSlots := self change: aClass class slots with: [ :name | self newSlotNamed: name ].
	classVariables := self change: aClass classVariables with: [ :name | self newClassVariableNamed: name ].

	self redefine: aClass with: [ :builder |
		builder
			slots: slots;
			classSlots: classSlots;
			sharedVariables: classVariables ].

	isNew := [ :variable | (oldNames includes: variable name) not ].
	self compileUsersOf: (slots select: isNew) in: aClass.
	self compileUsersOf: (classSlots select: isNew) in: aClass class.
	self compileUsersOf: (classVariables select: isNew) in: aClass
]

{ #category : 'modifying' }
ShRecompilationStressTest >> modify: aNumber timesWithSeed: anInteger [
	"Modify the copies at random, the root more often: its subclasses are rebuilt too. After each modification, check the methods of the classes that it rebuilt"

	random := Random seed: anInteger.
	aNumber timesRepeat: [
		| class |
		class := random next < 0.5
			         ifTrue: [ copies first ]
			         ifFalse: [ copies atRandom: random ].
		self modify: class.
		self assertEmpty: (ShRecompilationOracle new differencesIn: class withAllSubclasses) ]
]

{ #category : 'modifying' }
ShRecompilationStressTest >> newClassVariableNamed: aSymbol [
	"A new name can be the one of a global that the methods use. The kinds of class variables compile to different code: a LazyClassVariable puts its default in the methods that read it"

	| name globals |
	globals := #( #OrderedCollection #Array #Dictionary #String ) reject: [ :each | copies anySatisfy: [ :copy | copy classVarNames includes: each ] ].
	name := (globals isEmpty or: [ random next < 0.7 or: [ aSymbol first isUppercase ] ])
		        ifTrue: [ aSymbol capitalized ]
		        ifFalse: [ globals atRandom: random ].
	^ (random nextInteger: 3)
		  caseOf: {
				  ([ 1 ] -> [ name asClassVariable ]).
				  ([ 2 ] -> [ name => LazyClassVariable default: self newDefault ]).
				  ([ 3 ] -> [ name => InitializedClassVariable default: self newDefault ]) }
]

{ #category : 'modifying' }
ShRecompilationStressTest >> newDefault [
	"1 and 1.0 are equal, but they are two literals"

	^ #( 1 1.0 2 nil 'text' text ) atRandom: random
]

{ #category : 'modifying' }
ShRecompilationStressTest >> newName [

	nameCount := nameCount + 1.
	^ ('stress' , nameCount printString) asSymbol
]

{ #category : 'modifying' }
ShRecompilationStressTest >> newSlotNamed: aSymbol [
	"The kinds of slots compile to different code, and initialize the new instances differently"

	^ (random nextInteger: 6)
		  caseOf: {
				  ([ 1 ] -> [ aSymbol asSlot ]).
				  ([ 2 ] -> [ aSymbol => InitializedSlot default: self newDefault ]).
				  ([ 3 ] -> [ aSymbol => WeakSlot ]).
				  ([ 4 ] -> [ aSymbol => ComputedSlot with: #class ]).
				  ([ 5 ] -> [ aSymbol => ProcessLocalSlot ]).
				  ([ 6 ] -> [ aSymbol => LazySlot default: self newDefault ]) }
]

{ #category : 'running' }
ShRecompilationStressTest >> setUp [

	super setUp.
	nameCount := 0.
	copies := OrderedCollection new.
	self copy: 4 classesOf: OCLiteralNode
]

{ #category : 'tests' }
ShRecompilationStressTest >> testRandomModificationsKeepTheMethodsOfACompilation [

	self timeLimit: 1 minute.
	1 to: 5 do: [ :seed | self modify: 10 timesWithSeed: seed ]
]
