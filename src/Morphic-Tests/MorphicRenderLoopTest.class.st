"
I test that a `MorphicRenderLoop` cycles the world it was given.

The Morphic UI process, a menu waiting for a choice and a hand capturing events all run a render loop. Each loop must cycle its own world and no other: a test typing through the hand of its own world makes that world the global `ActiveWorld`, and a loop that cycled the active world ran that test world from the UI process.

My worlds are new instances: I never cycle the global `World`.
"
Class {
	#name : 'MorphicRenderLoopTest',
	#superclass : 'TestCase',
	#category : 'Morphic-Tests-Kernel',
	#package : 'Morphic-Tests',
	#tag : 'Kernel'
}

{ #category : 'helpers' }
MorphicRenderLoopTest >> newWorld [
	"A world cycles the events of its hands, so it needs one"

	| world hand |
	world := WorldMorph new.
	hand := HandMorph new.
	world addHand: hand.
	world activeHand: hand.
	^ world
]

{ #category : 'tests' }
MorphicRenderLoopTest >> testDeferRunsInItsWorld [

	| world ran |
	world := self newWorld.
	ran := false.
	(MorphicRenderLoop on: world) defer: [ ran := true ].
	world doOneCycle.
	self assert: ran
]

{ #category : 'tests' }
MorphicRenderLoopTest >> testDoOneCycleCyclesItsWorld [

	| world ran |
	world := self newWorld.
	ran := false.
	world defer: [ ran := true ].
	(MorphicRenderLoop on: world) doOneCycle.
	self assert: ran
]

{ #category : 'tests' }
MorphicRenderLoopTest >> testDoOneCycleDoesNotCycleTheActiveWorld [

	| world other ran |
	world := self newWorld.
	other := self newWorld.
	ran := false.
	other defer: [ ran := true ].
	"A hand sending an event to its focus makes its world active the same way"
	other becomeActiveDuring: [ (MorphicRenderLoop on: world) doOneCycle ].
	self deny: ran
]
