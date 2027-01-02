Class {
	#name : 'HiExamplesTest',
	#superclass : 'TestCase',
	#category : 'Hiedra-Tests-Model',
	#package : 'Hiedra-Tests',
	#tag : 'Model'
}

{ #category : 'helpers' }
HiExamplesTest >> newWorld [
	"A world of the test's own, with a hand: windows ask the world's active hand for the keyboard focus when they open"

	| world hand |
	world := WorldMorph new.
	hand := HandMorph new.
	world addHand: hand.
	world activeHand: hand.
	^ world
]

{ #category : 'tests' }
HiExamplesTest >> testHiExample [

	HiFastTableExample openExample: #randomlyGenerated in: self newWorld
]
