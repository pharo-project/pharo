"
I am a world renderer for tests: when activated, I only count my activations (`activationCount`). Tests check with me how `AbstractWorldRenderer` activates a renderer, without opening a window.

I answer the session that tests give me (`currentSession:`) instead of the image's. Tests change it to simulate a new image start, without saving or restarting the image.

## Invariants and Assumptions

- I am never chosen to render a world: `isApplicableFor:` answers false.
- I start in a session of my own, never activated in it.
"
Class {
	#name : 'WorldRendererMock',
	#superclass : 'AbstractWorldRenderer',
	#instVars : [
		'activationCount',
		'currentSession'
	],
	#category : 'Morphic-Tests-Mocks',
	#package : 'Morphic-Tests',
	#tag : 'Mocks'
}

{ #category : 'testing' }
WorldRendererMock class >> isApplicableFor: aWorld [

	^ false
]

{ #category : 'accessing' }
WorldRendererMock >> activationCount [

	^ activationCount
]

{ #category : 'accessing' }
WorldRendererMock >> currentSession [

	^ currentSession
]

{ #category : 'accessing' }
WorldRendererMock >> currentSession: aWorkingSession [

	currentSession := aWorkingSession
]

{ #category : 'activation' }
WorldRendererMock >> doActivate [

	activationCount := activationCount + 1
]

{ #category : 'initialization' }
WorldRendererMock >> initialize [

	super initialize.
	activationCount := 0.
	currentSession := WorkingSession new
]
