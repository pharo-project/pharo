"
I check how a world renderer is activated: it is told whether the image is starting, and it activates once per session.

## Design Rationale

- Only `UIManager class>>startUp:` knows that the image is starting. The flag goes down through `WorldState>>worldRenderer:whenImageStarting:` and `AbstractWorldRenderer>>activateWhenImageStarting:` to `doActivateWhenImageStarting:`, where a renderer can renew what did not survive the previous session. `WorldState>>worldRenderer:`, sent for instance when a native window opens, tells that the image is not starting.
- A renderer remembers the session it was activated in, not a boolean. A renderer saved in the image by a previous session is not active any more: its window did not survive the snapshot, so it activates again and opens a new one.
- I use a `WorldRendererMock`, which only remembers the flag and counts its activations: no window opens, so I run in a headless image too. Its session is given by the test, which simulates a new image start without saving the image.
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

	renderer activateWhenImageStarting: true.
	renderer currentSession: WorkingSession new.
	renderer activateWhenImageStarting: true.
	self assert: renderer activationCount equals: 2
]

{ #category : 'tests' }
WorldRendererActivationTest >> testActivateWhenImageStartingTellsTheRenderer [

	renderer activateWhenImageStarting: true.
	self assert: renderer imageStarting
]

{ #category : 'tests' }
WorldRendererActivationTest >> testActivatingAgainInTheSameSessionDoesNotActivate [

	renderer activateWhenImageStarting: true.
	renderer activateWhenImageStarting: false.
	self assert: renderer activationCount equals: 1
]

{ #category : 'tests' }
WorldRendererActivationTest >> testWorldRendererTellsThatTheImageIsNotStarting [

	WorldState new worldRenderer: renderer.
	self deny: renderer imageStarting
]

{ #category : 'tests' }
WorldRendererActivationTest >> testWorldRendererWhenImageStartingTellsTheRenderer [

	WorldState new worldRenderer: renderer whenImageStarting: true.
	self assert: renderer imageStarting
]
