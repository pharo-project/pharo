"
I test how AtomicSharedQueue wakes readers and releases the queue. I use process steps and semaphores to control when each process runs.
"
Class {
	#name : 'AtomicSharedQueueTest',
	#superclass : 'TestCase',
	#category : 'Collections-Atomic-Tests-Base',
	#package : 'Collections-Atomic-Tests',
	#tag : 'Base'
}

{ #category : 'helper methods' }
AtomicSharedQueueTest >> assertReaderGets: expected from: queue after: aBlock [
	"Run the reader until it waits. Only then let the other process release the queue."

	| done waiting result |

	result := nil.
	done := Semaphore new.
	waiting := [ result := queue next. done signal ] forkAt: Processor activePriority + 1.
	[
		self assert: waiting isWaiting.
		aBlock value.
		self deny: (done waitTimeoutMilliseconds: 2000).
		self assert: result equals: expected ]
		ensure: [ waiting terminate ]
]

{ #category : 'helper methods' }
AtomicSharedQueueTest >> queueWithRemovedItem [

	| queue |

	queue := AtomicSharedQueue new.
	queue nextPut: 1.
	self assert: queue next equals: 1.
	^ queue
]

{ #category : 'helper methods' }
AtomicSharedQueueTest >> step: aProcess until: aBlock [

	5000 timesRepeat: [
		aBlock value ifTrue: [ ^ self ].
		"At this point, terminateRealActive would stop the test runner."
		aProcess suspendedContext selector == #terminateRealActive ifTrue: [
			self fail: 'The process finished before it reached the expected state' ].
		aProcess step ].
	self fail: 'The process did not reach the expected state'
]

{ #category : 'helper methods' }
AtomicSharedQueueTest >> step: aProcess untilEntering: aSelector [

	self step: aProcess until: [ aProcess suspendedContext selector == aSelector ]
]

{ #category : 'tests' }
AtomicSharedQueueTest >> testFlushDoesNotClearSignalForNewItem [

	| queue reader flush result done |

	queue := AtomicSharedQueue new.
	result := nil.
	done := Semaphore new.
	reader := [ result := queue next. done signal ] newProcess.
	flush := [ queue flush ] newProcess priority: Processor activePriority + 1.
	[
		self step: reader untilEntering: #waitForNewItems.
		queue nextPut: 1.
		self step: flush untilEntering: #signalNoMoreItems.
		queue nextPut: 2.
		flush resume.
		reader resume.
		self deny: (done waitTimeoutMilliseconds: 2000).
		self assert: result equals: 2 ]
		ensure: [ flush terminate. reader terminate ]
]

{ #category : 'tests' }
AtomicSharedQueueTest >> testNextOrNilAnswersTheItemAndNilWhenEmpty [
	"The nextIfNone: override must preserve the result of nextOrNil."

	| queue |

	queue := AtomicSharedQueue new.
	self assert: queue nextOrNil isNil.
	queue nextPut: 1; nextPut: 2.
	self assert: queue nextOrNil equals: 1.
	self assert: queue nextOrNil equals: 2.
	self assert: queue nextOrNil isNil
]

{ #category : 'tests' }
AtomicSharedQueueTest >> testPeekDoesNotClearSignalForNewItem [
	"Pause the reader before its wait. Let peek see an empty queue before the writer adds the item."

	| queue reader peeker result done |

	queue := AtomicSharedQueue new.
	result := nil.
	done := Semaphore new.
	reader := [ result := queue next. done signal ] newProcess.
	peeker := [ queue peek ] newProcess priority: Processor activePriority + 1.
	[
		self step: reader untilEntering: #waitForNewItems.
		self step: peeker untilEntering: #isCircular.
		self step: peeker untilEntering: #peek.
		queue nextPut: 1.
		peeker resume.
		reader resume.
		self deny: (done waitTimeoutMilliseconds: 2000).
		self assert: result equals: 1 ]
		ensure: [ peeker terminate. reader terminate ]
]

{ #category : 'tests' }
AtomicSharedQueueTest >> testQueueIsFreeAfterReaderIsTerminatedInARead [
	"If a reader stops during the scan, the next reader must be able to read a new item."

	| queue reader |

	queue := self queueWithRemovedItem.
	reader := [ queue next ] newProcess.
	[
		self step: reader untilEntering: #signalNoMoreItems.
		self assert: queue dummy isCircular ]
		ensure: [ reader terminate ].
	self deny: queue dummy isCircular.
	queue nextPut: 2.
	self assert: queue nextOrNil equals: 2
]

{ #category : 'tests' }
AtomicSharedQueueTest >> testReaderGetsItemThatCameWhileItResetTheSignals [
	"A writer adds an item just before the reader resets the signals."

	| queue reader result done |

	queue := self queueWithRemovedItem.
	result := nil.
	done := Semaphore new.
	reader := [ result := queue next. done signal ] newProcess.
	[
		self step: reader untilEntering: #signalNoMoreItems.
		queue nextPut: 2.
		reader resume.
		self deny: (done waitTimeoutMilliseconds: 2000).
		self assert: result equals: 2 ]
		ensure: [ reader terminate ]
]

{ #category : 'tests' }
AtomicSharedQueueTest >> testSecondReaderGetsItemWhenFirstReaderHadTheLock [

	| queue first result done |

	queue := AtomicSharedQueue new.
	queue nextPut: 1; nextPut: 2.
	result := nil.
	done := Semaphore new.
	first := [ result := queue next. done signal ] newProcess.
	[
		self step: first until: [ queue dummy isCircular ].
		self assertReaderGets: 2 from: queue after: [ first resume ].
		self deny: (done waitTimeoutMilliseconds: 2000).
		self assert: result equals: 1 ]
		ensure: [ first terminate ]
]

{ #category : 'tests' }
AtomicSharedQueueTest >> testWaitingReaderGetsItemWhenFlushLeavesIt [

	| queue gate flush |

	queue := AtomicSharedQueue new.
	queue nextPut: 1.
	gate := Semaphore new.
	flush := [ queue flushAllSuchThat: [ :each | gate wait. false ] ] forkAt: Processor activePriority + 1.
	[
		self assert: queue dummy isCircular.
		self assertReaderGets: 1 from: queue after: [ gate signal ] ]
		ensure: [ flush terminate ]
]

{ #category : 'tests' }
AtomicSharedQueueTest >> testWaitingReaderGetsItemWhenOtherReaderFindsNothing [

	| queue other |

	queue := self queueWithRemovedItem.
	other := [ queue nextOrNil ] newProcess.
	[
		self assertReaderGets: 2 from: queue after: [
			self step: other untilEntering: #signalNoMoreItems.
			queue nextPut: 2.
			other resume ] ]
		ensure: [ other terminate ]
]

{ #category : 'tests' }
AtomicSharedQueueTest >> testWaitingReaderGetsItemWhenOtherReaderIsTerminated [

	| queue other |

	queue := self queueWithRemovedItem.
	other := [ queue next ] newProcess.
	[
		self assertReaderGets: 2 from: queue after: [
			self step: other untilEntering: #signalNoMoreItems.
			queue nextPut: 2.
			other terminate ] ]
		ensure: [ other terminate ]
]

{ #category : 'tests' }
AtomicSharedQueueTest >> testWaitingReaderGetsItemWhenSearchIsTerminatedDuringReset [

	| queue search |

	queue := self queueWithRemovedItem.
	search := [ queue nextOrNilSuchThat: [ :each | false ] ] newProcess.
	[
		self assertReaderGets: 2 from: queue after: [
			self step: search untilEntering: #signalNoMoreItems.
			queue nextPut: 2.
			search terminate ] ]
		ensure: [ search terminate ]
]

{ #category : 'tests' }
AtomicSharedQueueTest >> testWaitingReaderGetsItemWhenSearchMatchesNothing [

	| queue gate search |

	queue := AtomicSharedQueue new.
	queue nextPut: 1.
	gate := Semaphore new.
	search := [ queue nextOrNilSuchThat: [ :each | gate wait. false ] ] forkAt: Processor activePriority + 1.
	[
		self assert: queue dummy isCircular.
		self assertReaderGets: 1 from: queue after: [ gate signal ] ]
		ensure: [ search terminate ]
]

{ #category : 'tests' }
AtomicSharedQueueTest >> testWaitingReaderGetsItemWhenSelectiveFlushStopsAfterPredicate [

	| queue flush |

	queue := AtomicSharedQueue new.
	queue nextPut: 1.
	flush := [ queue flushAllSuchThat: [ :each | false ] ] newProcess.
	[
		self step: flush untilEntering: #isCircular.
		self assert: queue dummy isCircular.
		self assertReaderGets: 1 from: queue after: [ flush terminate ] ]
		ensure: [ flush terminate ]
]

{ #category : 'tests' }
AtomicSharedQueueTest >> testWaitingReaderGetsNextItemWhenFlushIsTerminated [
	"The flush block received the first item. Only the second item must remain."

	| queue gate flush |

	queue := AtomicSharedQueue new.
	queue nextPut: 1; nextPut: 2.
	gate := Semaphore new.
	flush := [ queue flush: [ :each | gate wait ] ] forkAt: Processor activePriority + 1.
	[
		self assert: queue dummy isCircular.
		self assertReaderGets: 2 from: queue after: [ flush terminate ] ]
		ensure: [ flush terminate ]
]
