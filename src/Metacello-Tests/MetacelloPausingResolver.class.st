"
I am a resolver for tests: I say that I am paused and wait to be let go, then resolve as MetacelloInteractiveResolver does. A test holds a script in the middle of its execution with me, while it runs another.
"
Class {
	#name : 'MetacelloPausingResolver',
	#superclass : 'MetacelloInteractiveResolver',
	#instVars : [
		'paused',
		'resume'
	],
	#category : 'Metacello-Tests-Resolution',
	#package : 'Metacello-Tests',
	#tag : 'Resolution'
}

{ #category : 'instance creation' }
MetacelloPausingResolver class >> signalling: aSemaphore waitingFor: anotherSemaphore [
	"A resolver that signals aSemaphore, then waits for anotherSemaphore before resolving"

	^ self new
		  setPaused: aSemaphore resume: anotherSemaphore;
		  yourself
]

{ #category : 'resolving' }
MetacelloPausingResolver >> resolveRoots: someProjectSpecs engine: anEngine [

	paused signal.
	resume wait.
	^ super resolveRoots: someProjectSpecs engine: anEngine
]

{ #category : 'initialization' }
MetacelloPausingResolver >> setPaused: aSemaphore resume: anotherSemaphore [

	paused := aSemaphore.
	resume := anotherSemaphore
]
