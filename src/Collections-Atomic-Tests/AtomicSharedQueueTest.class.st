"
SUnit tests for the wake-up and lock handling of AtomicSharedQueue. Each test steps reader processes by hand to force one interleaving.
"
Class {
	#name : 'AtomicSharedQueueTest',
	#superclass : 'TestCase',
	#category : 'Collections-Atomic-Tests-Base',
	#package : 'Collections-Atomic-Tests',
	#tag : 'Base'
}

{ #category : 'tests' }
AtomicSharedQueueTest >> testNextOrNilAnswersTheItemAndNilWhenEmpty [
	"nextOrNil goes through AtomicSharedQueue>>nextIfNone:. It must still answer the item, and nil when the queue is empty."

	| queue |

	queue := AtomicSharedQueue new.
	self assert: queue nextOrNil isNil.
	queue nextPut: 1; nextPut: 2.
	self assert: queue nextOrNil equals: 1.
	self assert: queue nextOrNil equals: 2.
	self assert: queue nextOrNil isNil
]

{ #category : 'tests' }
AtomicSharedQueueTest >> testQueueIsFreeAfterReaderIsTerminatedInARead [
	"A reader is terminated while it has the lock of the queue. The queue must be free after that, and a new item must be there for the next reader."

	| queue reader steps |

	queue := AtomicSharedQueue new.
	queue nextPut: 1.
	self assert: queue next equals: 1.
	reader := [ queue next ] newProcess.
	steps := 0.
	[ reader suspendedContext selector == #signalNoMoreItems or: [ steps > 5000 ] ]
		whileFalse: [ reader step. steps := steps + 1 ].
	self assert: reader suspendedContext selector equals: #signalNoMoreItems.
	self assert: queue dummy isCircular.
	reader terminate.
	self deny: queue dummy isCircular.
	queue nextPut: 2.
	self assert: queue nextOrNil equals: 2
]

{ #category : 'tests' }
AtomicSharedQueueTest >> testReaderGetsItemThatCameWhileItResetTheSignals [
	"A reader finds only a removed item and is about to reset the signals. A writer puts an item in at that moment. The reader must get the item."

	| queue reader result steps deadline |

	queue := AtomicSharedQueue new.
	queue nextPut: 1.
	self assert: queue next equals: 1.
	reader := [ result := queue next ] newProcess.
	steps := 0.
	[ reader suspendedContext selector == #signalNoMoreItems or: [ steps > 5000 ] ]
		whileFalse: [ reader step. steps := steps + 1 ].
	self assert: reader suspendedContext selector equals: #signalNoMoreItems.
	queue nextPut: 2.
	[
		reader resume.
		deadline := Time millisecondClockValue + 2000.
		[ result isNil and: [ Time millisecondClockValue < deadline ] ] whileTrue: [ (Delay forMilliseconds: 5) wait ].
		self assert: result equals: 2 ]
		ensure: [ reader terminate ]
]

{ #category : 'tests' }
AtomicSharedQueueTest >> testSecondReaderGetsItemWhenFirstReaderHadTheLock [
	"Reader A has the lock of the queue. Reader B wakes for the second item, finds the queue locked and waits again. When reader A is done, reader B must get the second item."

	| queue readerA readerB gotA gotB steps deadline |

	queue := AtomicSharedQueue new.
	queue nextPut: 1; nextPut: 2.
	readerA := [ gotA := queue next ] newProcess.
	steps := 0.
	[ queue dummy isCircular or: [ steps > 5000 ] ] whileFalse: [ readerA step. steps := steps + 1 ].
	self assert: queue dummy isCircular.
	readerB := [ gotB := queue next ] forkAt: Processor activePriority + 1.
	[
		self assert: gotB isNil.
		readerA resume.
		deadline := Time millisecondClockValue + 2000.
		[ gotB isNil and: [ Time millisecondClockValue < deadline ] ] whileTrue: [ (Delay forMilliseconds: 5) wait ].
		self assert: gotA equals: 1.
		self assert: gotB equals: 2 ]
		ensure: [ readerA terminate. readerB terminate ]
]
