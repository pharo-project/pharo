"
I test what AtomicSharedQueue adds to a wait-free queue: a process waits in next until there is an item
"
Class {
	#name : 'AtomicSharedQueueTest',
	#superclass : 'TestCase',
	#category : 'Collections-Atomic-Tests',
	#package : 'Collections-Atomic-Tests'
}

{ #category : 'tests' }
AtomicSharedQueueTest >> testIsWaitedByAProcessUntilThereIsAnItem [
	"The process has a higher priority, so it runs until it waits"

	| queue process |
	queue := AtomicSharedQueue new.
	process := [ queue next ] forkAt: Processor activePriority + 1.
	self assert: (queue isWaitedBy: process).

	queue nextPut: 1.
	self deny: (queue isWaitedBy: process)
]

{ #category : 'tests' }
AtomicSharedQueueTest >> testIsNotWaitedByAProcessThatWaitsForSomethingElse [

	| queue semaphore process |
	queue := AtomicSharedQueue new.
	semaphore := Semaphore new.
	process := [ semaphore wait ] forkAt: Processor activePriority + 1.
	[
		self assert: process isWaiting.
		self deny: (queue isWaitedBy: process) ] ensure: [ process terminate ]
]
