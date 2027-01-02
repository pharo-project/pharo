"
SUnit tests for the system wide shared random generator
"
Class {
	#name : 'SharedRandomTest',
	#superclass : 'TestCase',
	#instVars : [
		'generator'
	],
	#category : 'Random-Tests',
	#package : 'Random-Tests'
}

{ #category : 'private' }
SharedRandomTest >> draws: anInteger from: aRandom using: aBlock [

	^ (1 to: anInteger) collect: [ :each | aBlock value: aRandom ]
]

{ #category : 'running' }
SharedRandomTest >> setUp [

	super setUp.
	generator := SharedRandom globalGenerator
]

{ #category : 'running' }
SharedRandomTest >> tearDown [

	SharedRandom globalGenerator: generator.
	super tearDown
]

{ #category : 'tests' }
SharedRandomTest >> testAtRandomOnCollectionDrawsFromTheGlobalGenerator [

	| expected first second |
	expected := self draws: 10 from: (Random seed: 42) using: [ :random | #( 1 2 3 4 5 6 7 8 ) atRandom: random ].
	SharedRandom globalGenerator: (SharedRandom seed: 42).
	first := (1 to: 10) collect: [ :each | #( 1 2 3 4 5 6 7 8 ) atRandom ].
	SharedRandom globalGenerator: (SharedRandom seed: 42).
	second := (1 to: 10) collect: [ :each | #( 1 2 3 4 5 6 7 8 ) atRandom ].
	self assert: first equals: second.
	self assert: first equals: expected
]

{ #category : 'tests' }
SharedRandomTest >> testAtRandomOnIntegerDrawsFromTheGlobalGenerator [

	| expected first second |
	expected := self draws: 10 from: (Random seed: 42) using: [ :random | 1000 atRandom: random ].
	SharedRandom globalGenerator: (SharedRandom seed: 42).
	first := (1 to: 10) collect: [ :each | 1000 atRandom ].
	SharedRandom globalGenerator: (SharedRandom seed: 42).
	second := (1 to: 10) collect: [ :each | 1000 atRandom ].
	self assert: first equals: second.
	self assert: first equals: expected
]

{ #category : 'tests' }
SharedRandomTest >> testGlobalGeneratorAnswersTheOneSet [

	| random |
	random := SharedRandom seed: 42.
	SharedRandom globalGenerator: random.
	self assert: SharedRandom globalGenerator identicalTo: random
]

{ #category : 'tests' }
SharedRandomTest >> testResetDropsTheGlobalGenerator [

	| random |
	random := SharedRandom seed: 42.
	SharedRandom globalGenerator: random.
	SharedRandom reset.
	self deny: SharedRandom globalGenerator identicalTo: random
]

{ #category : 'tests' }
SharedRandomTest >> testSettingNilLetsTheNextReadCreateANewGenerator [

	| random new |
	random := SharedRandom seed: 42.
	SharedRandom globalGenerator: random.
	SharedRandom globalGenerator: nil.
	new := SharedRandom globalGenerator.
	self assert: new class equals: SharedRandom.
	self deny: new identicalTo: random.
	self assert: SharedRandom globalGenerator identicalTo: new
]
