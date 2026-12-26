"
This is a thread-safe implementation of a queue with wait-free operations. 
It is guaranteed that any message sent to my instance (like adding new item, or fetching item) will not block sender, nor enter a waiting loop.

The implementation is based on atomicity of simple assignment operations, which can't be interrupted in a middle,
i.e. two assignment statements in a row, like:

x := y.
y := z.

can't be interrupted by interpreter and can be seen as a single atomic operation.


This implementation fits best for case, when multiple threads populating queue, but only single thread fetching items from it.

In given implementation, inserting new items into queue can't block the sender and insertion operation always takes constant time (if we ignore the possible GC interference here).
For reading/polling operations queue using a lock mechanism, which indicating that queue currently in the middle of extraction, and therefore, if some thread obtained a lock upon the queue, other threads must wait till one that obtained the lock will finish its operation(s) and release the lock.
All operations which may block the sender will answer the default value(s) instead. 



Implementation Notes

As mentioned above WaitfreeQueue relies on the VM treating simple assignment operations as uninterruptable.  It also ensures that reader and writer processes can't modify the same variables at the same time.

The queue consists of a linked list of AtomicQueueItems.  Each item contains a pointer to the next item and the object which is the queue entry.

An item can be:

- ""circular"", meaning that the next item is itself.
- a ""zombie"", meaning that the object points back to the queue's dummy object (more below).

Writing processes create a new item and then use atomic access to get the old tail entry and update the queue's tail variable.  They then own the old tail entry and can update its next variable at any time.  Because the queue's tail variable is updated atomically, any number of writer processes can be adding items to the queue.

A reader process uses atomic access to the get first item and make the dummy item circular.  At this point the reader process owns the linked list and can modify any item except the last one (which will be circular).  Any other process attempting to read the queue will find the dummy object is circular and return nil - meaning the queue is either empty or locked.

If the reader process wants to return the object from the last item in the linked list (which may be owned by a writer process), it will retrieve the object and then mark the item as a zombie, i.e. set the item's object to the queue's dummy item.  The zombie item will then be removed by a later reader process when it is no longer last in the linked list.

Once the reader process has retrieved the object it sets the dummy item's next variable to the first item in the linked list, making the queue avilable again to other processes.
"
Class {
	#name : 'WaitfreeQueue',
	#superclass : 'AtomicCollection',
	#instVars : [
		'tail',
		'dummy'
	],
	#category : 'Collections-Atomic-Base',
	#package : 'Collections-Atomic',
	#tag : 'Base'
}

{ #category : 'instance creation' }
WaitfreeQueue class >> new: anInteger [
	"Just to match SharedQueue protocol"
	^self new
]

{ #category : 'instance creation' }
WaitfreeQueue class >> withAll: aCollection [
	"Answer an instance of the receiver initialized with the supplied collection of items"

	^ self new initializeWithAll: aCollection
]

{ #category : 'private - accessing' }
WaitfreeQueue >> dummy [
	"Answer the dummy entry of the receiver.
	This is internal state and is only for automated unit testing"

	^dummy
]

{ #category : 'accessing' }
WaitfreeQueue >> findFirst: aBlock [
	"Note, this method only for backward compatibility. It duplicating the semantics of #nextOrNilSuchThat: completely.
	Use #nextOrNilSuchThat: instead "


	^ self nextOrNilSuchThat: aBlock
]

{ #category : 'accessing' }
WaitfreeQueue >> flush [
	self flush: [:ea | ]
]

{ #category : 'accessing' }
WaitfreeQueue >> flush: aFlushBlock [
	"Remove each item that the block receives, even if the block exits early."

	| item |

	(item := dummy makeCircular) == dummy ifTrue: [ ^ self ].
	[
		[ | object |
			object := item object.
			object == dummy ifFalse: [
				[ aFlushBlock value: object ] ensure: [ item object: dummy ] ].
			item isCircular ifTrue: [
				self signalNoMoreItems.
				^ self ].
			item := item next ] repeat ]
		ensure: [ dummy next: item ]
]

{ #category : 'accessing' }
WaitfreeQueue >> flushAllSuchThat: aBlock [
	"Remove all items that satisfy aBlock. Keep the other items in their original order."

	| item first |

	(first := dummy makeCircular) == dummy ifTrue: [ ^ self ].
	item := first.
	[
		[ | object |
			object := item object.
			(object ~~ dummy and: [ aBlock value: object ]) ifTrue: [
				item object: dummy ].
			item isCircular ifTrue: [ ^ self ].
			item := item next ] repeat ]
		ensure: [ dummy next: first ]
]

{ #category : 'initialization' }
WaitfreeQueue >> initialize [
	dummy := AtomicQueueItem new.
	dummy object: dummy.
	tail := dummy
]

{ #category : 'initialization' }
WaitfreeQueue >> initializeWithAll: aCollection [
	"Initialize the receiver with the supplied items (AtomicQueueItem).
	This method is not thread safe and should only be used for initialising the queue prior to normal operation (and is normally used only for testing)."

	dummy next: aCollection first.
	1 to: aCollection size - 1 do: [ :i |
		(aCollection at: i) next: (aCollection at: i+1) ].
	tail := aCollection last
]

{ #category : 'testing' }
WaitfreeQueue >> isEmpty [
	"Answer true if queue contains at least one element.
	Note, that answer is non-deterministic, because sender could be interrupted at any moment,
	means that even if message answers true, there is no any guarantees that consequent #nextXX messages could
	retrieve item(s) from queue.

	Therefore use of this method is discouraged.
	This test will work only if sender is the only process, which fetching items from queue. If there are two or more processes which
	fetching items from queue, using this method makes no sense "

	| item |

	item := dummy next.

	[  item object == dummy ] whileTrue: [
		item isCircular ifTrue: [ ^ true ].
		item := item next.
	].

	^ false
]

{ #category : 'accessing' }
WaitfreeQueue >> itemCount [
	"Answer the number of items in the queue including zombies.
	If queue is currently in the middle of extraction by other process, give a (very) approximate answer.

	This method has a non-deterministic result due to the design of the concurrent shared queue.
	"

	| item count |

	item := dummy.

	count := 0.
	[ item := item next. item == dummy ifFalse: [ count := count + 1 ]. item isCircular ] whileFalse.

	count = 0 ifTrue: [
		"if queue is locked by other process, check the tail and give a (very) approximate answer."
		^ tail object == dummy ifTrue: [ 0 ] ifFalse: [ 1 ]
		].

	^ count
]

{ #category : 'accessing' }
WaitfreeQueue >> nextIfNone: aBlock [
	"Return the next item. If the queue is empty or busy, return the value of aBlock."

	| item result |

	(item := dummy makeCircular) == dummy ifTrue: [ ^ aBlock value ].

	"Restore the link if the scan stops early. Remove the item and release the lock
	after the scan so cleanup cannot overwrite a later change to the queue."
	result := [
		| object |
		[ (object := item object) == dummy and: [ item isCircular not ] ] whileTrue: [
			item := item next ].
		object == dummy ifTrue: [ self signalNoMoreItems ].
		object ] ifCurtailed: [ dummy next: item ].

	result == dummy ifTrue: [
		dummy next: item.
		^ aBlock value ].

	item object: dummy.
	dummy next: item next.
	^ result
]

{ #category : 'accessing' }
WaitfreeQueue >> nextOrNil [
	"Fetch next item from queue, or nil if queue is either empty or in the middle of extraction by other process.
	If queue can contain a nil as element, use #nextIfNone: instead "
	^ self nextIfNone: nil
]

{ #category : 'accessing' }
WaitfreeQueue >> nextOrNilSuchThat: aBlock [
	"Remove the first match. Return nil if the queue is busy or no item matches.
	The block can make a non-local return."

	| first object |

	(first := dummy makeCircular) == dummy ifTrue: [ ^ nil ].
	^ [
		"Keep the last removed item until a writer links its successor."
		[ (object := first object) == dummy ] whileTrue: [
			first isCircular ifTrue: [
				self signalNoMoreItems.
				^ nil ].
			first := first next ].

		(aBlock value: object) ifTrue: [
			first object: dummy.
			first := first next.
			^ object ].
		self nextOrNilSuchThat: aBlock after: first ]
		ensure: [ dummy next: first ]
]

{ #category : 'private - accessing' }
WaitfreeQueue >> nextOrNilSuchThat: aBlock after: first [
	"The caller holds the lock. The first item did not match."

	| previous item object |

	previous := first.
	[ previous isCircular ] whileFalse: [
		item := previous next.
		object := item object.
		object == dummy
			ifTrue: [
				item isCircular ifTrue: [ ^ nil ].
				previous next: item next ]
			ifFalse: [
				(aBlock value: object) ifTrue: [
					item object: dummy.
					previous next: item next.
					^ object ].
				previous := item ] ].
	^ nil
]

{ #category : 'accessing' }
WaitfreeQueue >> nextPut: value [
	" Add new item to queue "
	| item oldTail |

	item := self newItem.
	item object: value.

	" atomic swap here"
	oldTail := tail.
	tail := item.

	"self interrupt"

	oldTail next: item.

	self signalAddedNewItem.

	^ value
]

{ #category : 'accessing' }
WaitfreeQueue >> peek [
	"Return the first item without removal, or nil if the queue is empty or busy.
	Another reader can take the item before the next read. Only a reader with the lock can reset signals."

	| item result |

	item := dummy next.

	[ (result := item object) == dummy ] whileTrue: [
		item isCircular ifTrue: [ ^ nil ].
		item := item next.
	].

	^ result
]

{ #category : 'printing' }
WaitfreeQueue >> printOn: aStream [

	aStream
		nextPutAll: self class name;
		nextPutAll: ' with ';
		print: self size;
	 	nextPutAll: ' items'
]

{ #category : 'accessing' }
WaitfreeQueue >> removeAll [
	"
	This message makes no sense in concurrent environment. There is no way to guarantee that when this method returns to sender, the queue will remain empty,
	because at any moment other process may interrupt current process and put new item(s) to queue.

	Therefore we just flush the queue and hope for the best"

	self flush
]

{ #category : 'accessing' }
WaitfreeQueue >> size [
	"Answer the size of queue.
	If queue is currently in the middle of extraction by other process, give a (very) approximate answer.

	This method having a non-deterministic results, because of nature of concurrent shared queue.
	"

	| item count |

	item := dummy.

	count := 0.
	[ item := item next. item object == dummy ifFalse: [ count := count + 1]. item isCircular ] whileFalse.

	count = 0 ifTrue: [
		"if queue is locked by other process, check the tail and give a (very) approximate answer."
		^ tail object == dummy ifTrue: [ 0 ] ifFalse: [ 1]
		].

	^ count
]

{ #category : 'private - accessing' }
WaitfreeQueue >> tail [
	"Answer the tail entry of the receiver.
	This is internal state and is only for automated unit testing"

	^tail
]
