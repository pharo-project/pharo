"
SUnit tests for shared queues
"
Class {
	#name : 'SharedQueueTest',
	#superclass : 'TestCase',
	#category : 'Collections-Sequenceable-Tests-Base',
	#package : 'Collections-Sequenceable-Tests',
	#tag : 'Base'
}

{ #category : 'tests' }
SharedQueueTest >> testBasics [
	| q |
	q := SharedQueue new.
	self should: [ q nextOrNil isNil ].
	self assert: q atEnd.
	q nextPut: 5.
	self assertCollection: q contents hasSameElements: #(5).
	self should: [ q nextOrNil = 5 ].
	self should: [ q nextOrNil isNil ].
	self assert: q atEnd
]

{ #category : 'tests' }
SharedQueueTest >> testContention1 [
	"Verify that two concurrent consumers do not lose or duplicate items when one consumes an already-queued value and the second blocks waiting for a subsequent #nextPut:.
	Step by step:
	1. Two items (5, 10) are enqueued and 5 is removed, leaving a single item (10) in the queue.
	2. Both reader processes are forked at a higher priority than the test process so they run deterministically before the next line: the first reader immediately pops 10 and finishes, while the second reader finds the queue empty and blocks waiting for an item.
	3. When the test process then calls `q nextPut: 10`, the blocked second reader wakes up immediately (higher priority), receives 10, and finishes before the assertions run."

	| q r1 r2 |
	q := SharedQueue new.
	q nextPut: 5.
	q nextPut: 10.
	self should: [ q nextOrNil = 5 ].
	[ r1 := q next ] forkAt: Processor activePriority + 1.
	[ r2 := q next ] forkAt: Processor activePriority + 1.
	q nextPut: 10.
	self should: [ r1 = 10 ].
	self should: [ r2 = 10 ].
	self should: [ q nextOrNil isNil ]
]

{ #category : 'tests' }
SharedQueueTest >> testNextOrNilSuchThat [
	| q item |
	q := SharedQueue new.
	q nextPut: 5.
	q nextPut: 6.
	item := q findFirst: [ :x | x even ].
	self should: [ item = 6 ].
	self should: [ q nextOrNil = 5 ].
	self should: [ q nextOrNil isNil ]
]
