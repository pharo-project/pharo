"
I am using semaphore to signal/wait for new items available in queue

I am introducing extra protocol - #next, which blocks the sender until 
it can successfully fetch next item from queue.

"
Class {
	#name : 'AtomicSharedQueue',
	#superclass : 'WaitfreeQueue',
	#instVars : [
		'availSema'
	],
	#category : 'Collections-Atomic-Base',
	#package : 'Collections-Atomic',
	#tag : 'Base'
}

{ #category : 'testing' }
AtomicSharedQueue >> hasPendingItems [

	(self isEmpty and: [ tail object == dummy ])
		ifTrue: [ ^ false ].
	^ true
]

{ #category : 'initialization' }
AtomicSharedQueue >> initialize [
	super initialize.
	availSema := Semaphore new
]

{ #category : 'accessing' }
AtomicSharedQueue >> next [
	"Fetch the next item from queue. If queue is locked or empty, block the sender until operation can complete"

	| result |

	[ | keepWaiting |
		keepWaiting := false.
		result := self nextIfNone: [ keepWaiting := true ].
		keepWaiting ] whileTrue: [ self waitForNewItems ].

	^ result
]

{ #category : 'signaling' }
AtomicSharedQueue >> signalAddedNewItem [
	availSema signal
]

{ #category : 'signaling' }
AtomicSharedQueue >> signalMayHaveItems [
	(availSema isSignaled not and: [ self hasPendingItems ])
		ifTrue: [ availSema signal ]
]

{ #category : 'signaling' }
AtomicSharedQueue >> signalNoMoreItems [
	"Queue appeared empty; drain stale excess signals and re-check so concurrent producers are not lost."
	availSema consumeAllSignals.
	self hasPendingItems
		ifTrue: [ availSema signal ]
]

{ #category : 'signaling' }
AtomicSharedQueue >> waitForNewItems [
	availSema wait
]
