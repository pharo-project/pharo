"
I check how a `WorldState` runs a cycle of its world, and how it reacts when drawing this world fails.

In the drawing test, I stand for the world that fails to draw and for the error handler, so the tests touch no global world or handler.

"
Class {
	#name : 'WorldStateTest',
	#superclass : 'TestCase',
	#instVars : [
		'handledErrors'
	],
	#category : 'Morphic-Tests-Kernel',
	#package : 'Morphic-Tests',
	#tag : 'Kernel'
}

{ #category : 'helpers' }
WorldStateTest >> displayWorld [
	"I stand for a world whose drawing fails outside of any morph"

	self error: 'drawing failed'
]

{ #category : 'helpers' }
WorldStateTest >> handleError: anError log: shouldLog [
	"I stand for the error handler of the world state"

	handledErrors add: anError
]

{ #category : 'helpers' }
WorldStateTest >> newNullWorld [
	"A world with a null renderer: it is not on screen and its cycles draw nothing"

	| world |
	world := WorldMorph new.
	world worldState worldRenderer: (NullWorldRenderer forWorld: world).
	^ world
]

{ #category : 'tests' }
WorldStateTest >> testActiveHandIsNeverNilDuringACycle [
	"The UI process can be preempted anywhere in a cycle, and the other processes expect the world to have an active hand. The world state records each active hand the cycle gives it"

	| hand state |
	hand := HandMorph new.
	state := WorldStateActiveHandRecorder new.
	state addHand: hand.

	state doOneCycleFor: self newNullWorld.

	self deny: (state recordedActiveHands includes: nil).
	self assert: state activeHand identicalTo: hand
]

{ #category : 'tests' }
WorldStateTest >> testFatalDrawingErrorGoesToTheErrorHandler [

	| state |
	handledErrors := OrderedCollection new.
	state := WorldState new.
	state worldRenderer: (NullWorldRenderer forWorld: WorldMorph new).
	state errorHandler: self.

	state displayWorldSafely: self.

	self assert: handledErrors size equals: 1.
	self assert: handledErrors first messageText equals: 'drawing failed'
]
