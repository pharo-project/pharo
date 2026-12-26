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

{ #category : 'accessing' }
AtomicSharedQueue >> flush: aFlushBlock [

	^ [ super flush: aFlushBlock ] ensure: [ self signalRemainingItems ]
]

{ #category : 'accessing' }
AtomicSharedQueue >> flushAllSuchThat: aBlock [

	^ [ super flushAllSuchThat: aBlock ] ensure: [ self signalRemainingItems ]
]

{ #category : 'initialization' }
AtomicSharedQueue >> initialize [
	super initialize.
	availSema := Semaphore new
]

{ #category : 'accessing' }
AtomicSharedQueue >> next [
	"Wait for an item if another reader holds the queue or the queue is empty."

	| result |

	[ | keepWaiting |
		keepWaiting := false.
		result := self nextIfNone: [ keepWaiting := true ].
		"A writer can add an item just before the reader resets the signals. Check the queue again before the wait."
		keepWaiting ] whileTrue: [ self isEmpty ifTrue: [ self waitForNewItems ] ].

	^ result
]

{ #category : 'accessing' }
AtomicSharedQueue >> nextIfNone: aBlock [
	"Wake another reader before the caller runs the fallback block. That block can wait."

	| failed result |

	failed := false.
	result := [ super nextIfNone: [ failed := true ] ]
		ensure: [ self signalRemainingItems ].
	failed ifTrue: [ ^ aBlock value ].
	^ result
]

{ #category : 'accessing' }
AtomicSharedQueue >> nextOrNilSuchThat: aBlock [

	^ [ super nextOrNilSuchThat: aBlock ] ensure: [ self signalRemainingItems ]
]

{ #category : 'signaling' }
AtomicSharedQueue >> signalAddedNewItem [
	availSema signal
]

{ #category : 'signaling' }
AtomicSharedQueue >> signalNoMoreItems [
	"queue is empty, reset sema signals"
	availSema consumeAllSignals
]

{ #category : 'signaling' }
AtomicSharedQueue >> signalRemainingItems [
	"A reader can use a signal while another process holds the queue lock.
	Wake a reader if an item remains after the operation."

	self isEmpty ifFalse: [ self signalAddedNewItem ]
]

{ #category : 'signaling' }
AtomicSharedQueue >> waitForNewItems [
	availSema wait
]
