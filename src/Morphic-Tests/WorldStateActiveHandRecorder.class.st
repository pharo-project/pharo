"
I am a `WorldState` that records each active hand it is given, so that tests can check the values other processes could see during a cycle.
"
Class {
	#name : 'WorldStateActiveHandRecorder',
	#superclass : 'WorldState',
	#instVars : [
		'recordedActiveHands'
	],
	#category : 'Morphic-Tests-Kernel',
	#package : 'Morphic-Tests',
	#tag : 'Kernel'
}

{ #category : 'hands' }
WorldStateActiveHandRecorder >> activeHand: aHand [

	recordedActiveHands add: aHand.
	super activeHand: aHand
]

{ #category : 'initialization' }
WorldStateActiveHandRecorder >> initialize [

	super initialize.
	recordedActiveHands := OrderedCollection new
]

{ #category : 'accessing' }
WorldStateActiveHandRecorder >> recordedActiveHands [

	^ recordedActiveHands
]
