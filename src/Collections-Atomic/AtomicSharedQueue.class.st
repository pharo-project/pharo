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
		"Look again before the wait: a writer can have put an item in after this reader reset the signals. #isEmpty answers true for a locked queue, and the reader that has the lock gives a signal after its read."
		keepWaiting ] whileTrue: [ self isEmpty ifTrue: [ self waitForNewItems ] ].

	^ result
]

{ #category : 'accessing' }
AtomicSharedQueue >> nextIfNone: aBlock [
	"A reader that woke for a later item can have found the queue locked by this reader. That reader waits again, and the signal for its item is used. Give a signal when items are left."

	| failed result |

	failed := false.
	result := super nextIfNone: [ failed := true ].
	failed ifTrue: [ ^ aBlock value ].
	self isEmpty ifFalse: [ self signalAddedNewItem ].
	^ result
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
AtomicSharedQueue >> waitForNewItems [
	availSema wait
]
