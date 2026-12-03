"
I check how a world renderer is activated: it activates once per session.

## Design Rationale

- A renderer remembers the session it was activated in, not a boolean. A renderer saved in the image by a previous session is not active any more: its window did not survive the snapshot, so it activates again and opens a new one.
- I use a `WorldRendererMock`, which only counts its activations: no window opens, so I run in a headless image too. Its session is given by the test, which simulates a new image start without saving the image.
"
Class {
	#name : 'WorldRendererActivationTest',
	#superclass : 'TestCase',
	#instVars : [
		'renderer'
	],
	#category : 'Morphic-Tests-Kernel',
	#package : 'Morphic-Tests',
	#tag : 'Kernel'
}

{ #category : 'running' }
WorldRendererActivationTest >> setUp [

	super setUp.
	renderer := WorldRendererMock new
]

{ #category : 'tests' }
WorldRendererActivationTest >> testARendererFromAPreviousSessionActivatesAgain [
	"A renderer saved in the image keeps its state, but its window did not survive the snapshot.
	When the image starts again, it must open a new window instead of using the dead one"

	renderer activate.
	renderer currentSession: WorkingSession new.
	renderer activate.
	self assert: renderer activationCount equals: 2
]

{ #category : 'tests' }
WorldRendererActivationTest >> testActivatingAgainInTheSameSessionDoesNotActivate [

	renderer activate.
	renderer activate.
	self assert: renderer activationCount equals: 1
]
