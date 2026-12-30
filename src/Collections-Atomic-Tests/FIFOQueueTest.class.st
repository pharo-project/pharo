"
SUnit tests for FIFO queues
"
Class {
	#name : 'FIFOQueueTest',
	#superclass : 'TestCase',
	#instVars : [
		'count'
	],
	#category : 'Collections-Atomic-Tests-Base',
	#package : 'Collections-Atomic-Tests',
	#tag : 'Base'
}

{ #category : 'instance creation' }
FIFOQueueTest >> newQueue [

	^ WaitfreeQueue new
]

{ #category : 'running' }
FIFOQueueTest >> runValidationTest [
	| q sema prio pusher feeder feeders r crit done |
	r := Random new.
	q := AtomicSharedQueue new.
	feeders := OrderedCollection new.
	count := 0.
	sema := Semaphore new.
	crit := Semaphore forMutualExclusion.
	done := Semaphore new.

	prio := Processor activePriority.
	pusher := [ sema wait.
	1 to: 100 do: [ :i | q nextPut: i ] ].
	feeder := [ sema wait.
	[ q next.
	crit critical: [ count := count + 1 ].
	count < 1000 ] whileTrue.
	done signal ].

	10
		timesRepeat: [ | proc |
			proc := pusher newProcess priority: prio + (r next * 10) asInteger - 5.
			proc resume.
			proc := feeder newProcess priority: prio + (r next * 10) asInteger - 10.
			feeders add: proc.
			proc resume ].

	" let them run "
	20 timesRepeat: [ sema signal ].
	Processor yield.

	done waitTimeoutSeconds: 10.

	feeders do: [ :ea | ea terminate ].
	self assert: count equals: 1000
]

{ #category : 'running' }
FIFOQueueTest >> runValidationTest2 [
	| q sema prio pusher r cnt |

	r := Random new.
	q := AtomicSharedQueue new.
	cnt := 0.
	sema := Semaphore new.

	prio := Processor activePriority.
	pusher := [ sema wait. 1 to: 100 do: [:i | q nextPut: i ]. Processor yield ].

	10 timesRepeat: [
		| proc |
		proc := pusher newProcess priority: prio + (r next * 10) asInteger  - 5.
		proc resume.
	].

	" let them run "
	10 timesRepeat: [ sema signal ].
	Processor yield.

	[ q next. cnt := cnt + 1. cnt < 1000 ] whileTrue.
"
	started := Time now asSeconds.
	[
	[ count < (1000) ] whileTrue: [
		Time now asSeconds - started > 20 ifTrue: [ self error: 'deadlock' ].
	 Processor yield ].
	] ensure: [
		feeders do: [:ea | ea terminate ]
	]
"
]

{ #category : 'tests' }
FIFOQueueTest >> testBasics [
	| q |
	q := self newQueue.

	q nextPut: 5.

	self assert: q peek equals: 5.
	self assert: q nextOrNil equals: 5.

	q nextPut: 10.
	q nextPut: 15.

	self assert: q nextOrNil equals: 10.
	self assert: q peek equals: 15.
	self assert: q nextOrNil equals: 15.

	self assert: q nextOrNil isNil
]

{ #category : 'tests' }
FIFOQueueTest >> testContention1 [
	| q r1 r2 |
	q := AtomicSharedQueue new.
	q nextPut: 5.
	q nextPut: 10.

	self assert: q nextOrNil equals: 5.

	[ r1 := q next ] fork.
	[ r2 := q next ] fork.
	Processor  yield.   "let the above two threads block"

	q nextPut: 10.
	Processor yield.

	self assert: r1 equals: 10.
	self assert: r2 equals: 10.
	self assert: q nextOrNil isNil
]

{ #category : 'tests' }
FIFOQueueTest >> testFlush [
	| q v sema |
	q := self newQueue.
	sema := Semaphore new.

	[ #( 1 2 3 4 5 6 7 8 9 10 ) do: [:each |
		q nextPut: each ]. sema signal ] fork.

	v := 0.

	sema wait.
	q flush: [:each | self assert: v < each. v := each ].

	self assert: v equals: 10
]

{ #category : 'tests' }
FIFOQueueTest >> testFlushAllSuchThat [
	| q |
	q := self newQueue.

	#( 1 2 3 4 5 6 7 8 9 10 ) do: [:each | q nextPut: each ].

	q flushAllSuchThat: [:each | each odd ].

	q flush: [:each | self assert: each even ].

	self assert: q nextOrNil isNil
]

{ #category : 'tests' }
FIFOQueueTest >> testHeavyContention [
	"run 10 threads, pushing new values to queue,
	and 10 threads pullung values from queue,
	at random priorities"

	| q sema prio pusher feeder
		feeders r crit done |

	r := Random new.
	q := AtomicSharedQueue new.
	feeders := OrderedCollection new.
	count := 0.
	sema := Semaphore new.
	crit := Semaphore forMutualExclusion.
	done := Semaphore new.

	prio := Processor activePriority.
	pusher := [ sema wait. 1 to: 100 do: [:i | q nextPut: i ]. ].
	feeder := [ sema wait.
		[ q next.  crit critical: [count := count + 1 ]. count < 1000 ] whileTrue. done signal ].

	10 timesRepeat: [
		| proc |
		proc := pusher newProcess priority: prio + (r next * 10) asInteger.
		proc resume.

		proc := feeder newProcess priority: prio + (r next * 10) asInteger.
		feeders add: proc.
		proc resume.
	].

	" let them run "
	20 timesRepeat: [ sema signal ].
	Processor yield.

	done waitTimeoutSeconds: 10.

	feeders do: [:ea | ea terminate ].
	self assert: count equals: 1000.
	self assert: q nextOrNil isNil
]

{ #category : 'tests' }
FIFOQueueTest >> testHeavyContention2 [
	"run 10 threads, pushing new values to queue,
	and 10 threads pullung values from queue,
	at random priorities"

	| q sema prio pusher feeder
		feeders r crit done |

	r := Random new.
	q := AtomicSharedQueue new.
	feeders := OrderedCollection new.
	count := 0.
	sema := Semaphore new.
	crit := Semaphore forMutualExclusion.
	done := Semaphore new.

	prio := Processor activePriority.
	pusher := [ sema wait. 1 to: 100 do: [:i | q nextPut: i ]. ].
	feeder := [ sema wait.
		[ q waitForNewItems. q next. crit critical: [count := count + 1 ]. count < 1000 ] whileTrue. done signal ].

	10 timesRepeat: [
		| proc |
		proc := pusher newProcess priority: prio + (r next * 10) asInteger - 5.
		proc resume.
		proc := feeder newProcess priority: prio + (r next * 10) asInteger - 5.
		feeders add: proc.
		proc resume.
	].

	" let them run "
	20 timesRepeat: [ sema signal ].
	Processor yield.

	done waitTimeoutSeconds: 10.

	feeders do: [:ea | ea terminate ].
	self assert: count equals: 1000.
	self assert: q nextOrNil isNil
]

{ #category : 'tests' }
FIFOQueueTest >> testHighPriorityConsumerDoesNotStarveLowPriorityHolder [
	| q first got lowDone highDone lowPriority highPriority lowProc highProc |
	q := AtomicSharedQueue new.
	q nextPut: #firstItem.
	(q instVarNamed: #availSema) consumeAllSignals.
	lowPriority := Processor activePriority - 2.
	highPriority := Processor activePriority - 1.
	got := nil.
	lowDone := Semaphore new.
	highDone := Semaphore new.
	[
		lowProc := [
			first := q dummy makeCircular.
			highProc := [
				got := q next.
				highDone signal ] forkAt: highPriority.
			q dummy next: first.
			q signalMayHaveItems.
			lowDone signal ] forkAt: lowPriority.

		self deny: (lowDone waitTimeoutSeconds: 2).
		self deny: (highDone waitTimeoutSeconds: 2).
		self assert: got equals: #firstItem ]
		ensure: [
			highProc ifNotNil: [ highProc terminate ].
			lowProc ifNotNil: [ lowProc terminate ] ]
]

{ #category : 'tests' }
FIFOQueueTest >> testLockedReaderHandoffWakesBlockedConsumer [
	| q first got done |
	q := AtomicSharedQueue new.
	q nextPut: #remaining.
	(q instVarNamed: #availSema) consumeAllSignals.

	first := q dummy makeCircular.
	got := nil.
	done := Semaphore new.
	[ got := q next.
	  done signal ] fork.
	Processor yield.

	q dummy next: first.
	q signalMayHaveItems.

	self deny: (done waitTimeoutSeconds: 2).
	self assert: got equals: #remaining
]

{ #category : 'tests' }
FIFOQueueTest >> testNextOrNilSuchThat [
	| q item |
	q := self newQueue.
	q nextPut: 5.
	q nextPut: 6.

	item := q nextOrNilSuchThat: [ :x | x even ].
	self assert: item equals: 6.

	self assert: q nextOrNil equals: 5.
	self should: q nextOrNil isNil
]

{ #category : 'tests' }
FIFOQueueTest >> testPeekDoesNotConsumeSignals [
	| q sema |
	q := AtomicSharedQueue new.
	sema := q instVarNamed: #availSema.
	sema signal.
	self assert: q peek isNil.
	self assert: sema isSignaled
]

{ #category : 'tests' }
FIFOQueueTest >> testSignalNoMoreItemsPreservesConcurrentProducerWakeup [
	| q sema got done consumer |
	q := AtomicSharedQueue new.
	sema := q instVarNamed: #availSema.
	q nextPut: #arrived.
	q signalNoMoreItems.
	self assert: sema isSignaled.

	got := nil.
	done := Semaphore new.
	[
		consumer := [
			q waitForNewItems.
			got := q nextOrNil.
			done signal ] fork.

		self deny: (done waitTimeoutSeconds: 2).
		self assert: got equals: #arrived ]
		ensure: [ consumer ifNotNil: [ consumer terminate ] ]
]

{ #category : 'tests' }
FIFOQueueTest >> testSize [
	| q |
	q := self newQueue.

	#( 1 2 3 4 5 6 7 8 9 10 ) do: [:each |
		q nextPut: each ].

	self assert: q size equals: 10
]

{ #category : 'tests' }
FIFOQueueTest >> testSuchThat [
	| q |
	q := self newQueue.

	#( 1 2 3 4 5 6 7 8 9 10 ) do: [:each |
		q nextPut: each ].

	self assert: (q nextOrNilSuchThat: [:e | e = 100 ]) isNil.

	self assert: (q nextOrNilSuchThat: [:e | e = 5 ]) equals: 5.

	9 timesRepeat: [
		self assert: (q nextOrNil isNotNil) ].

	self assert: q nextOrNil isNil
]
