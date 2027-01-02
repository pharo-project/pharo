Class {
	#name : 'TKTWorkerPoolTest',
	#superclass : 'TKTTestCase',
	#category : 'TaskIt-Tests-Worker',
	#package : 'TaskIt-Tests',
	#tag : 'Worker'
}

{ #category : 'tests' }
TKTWorkerPoolTest >> testPriorityAfterStart [

	| pool workerProcess newPriority doneSemaphore |
	newPriority := 32.
	pool := TKTWorkerPool new.
	pool name: 'Test pool'.
	pool poolMaxSize: 4.
	pool start.
	pool schedule: (TKTTask valuable: [ Semaphore new wait ]).
	doneSemaphore := Semaphore new.
	pool schedule: (TKTTask valuable: [ doneSemaphore signal ]).
	doneSemaphore waitTimeoutMilliseconds: 500.
	pool priority: newPriority.
	self assert: pool priority equals: newPriority.
	pool workers do: [ :each |
		workerProcess := each process process.
		self assert: workerProcess priority equals: newPriority ]
]

{ #category : 'tests' }
TKTWorkerPoolTest >> testPrioritySetBeforeStart [

	| pool workerProcess initialPriority doneSemaphore |
	initialPriority := 32.
	pool := TKTWorkerPool new.
	pool name: 'Test pool'.
	pool poolMaxSize: 4.
	pool priority: initialPriority.
	self assert: pool priority equals: initialPriority.
	pool start.
	pool schedule: (TKTTask valuable: [ Semaphore new wait ]).
	doneSemaphore := Semaphore new.
	pool schedule: (TKTTask valuable: [ doneSemaphore signal ]).
	doneSemaphore waitTimeoutMilliseconds: 500.
	pool workers do: [ :each |
		workerProcess := each process process.
		self assert: workerProcess priority equals: initialPriority ]
]

{ #category : 'tests' }
TKTWorkerPoolTest >> testReturnWorkerAfterAHandledError [

	| pool handler |

	pool := TKTWorkerPool new.
	pool poolMaxSize: 1.
	handler := TKTTestExceptionHandler new.
	pool start.
	[
		(pool future: [ 41 ]) waitForCompletion: 2 seconds.
		pool workers anyOne exceptionHandler: handler.
		pool schedule: [ Error signal ].
		self assert: ((pool future: [ 42 ]) synchronizeTimeout: 2 seconds) equals: 42.
		self assert: handler error class equals: Error
	] ensure: [ pool stop ]
]

{ #category : 'tests' }
TKTWorkerPoolTest >> testReturnWorkerAfterProcessTermination [

	| pool started process |
	pool := TKTWorkerPool new.
	pool poolMaxSize: 4.
	started := Semaphore new.
	pool start.
	[
		pool schedule: [ started signal. Semaphore new wait ].
		self deny: (started waitTimeoutSeconds: 2).
		process := pool workers anyOne process process.
		process terminate.
		self assert: process isTerminated.
		self assert: ((pool future: [ 42 ]) synchronizeTimeout: 2 seconds) equals: 42
	] ensure: [ pool stop ]
]

{ #category : 'tests' }
TKTWorkerPoolTest >> testWorkerPoolCretesWorkersWhenExecutingATask [
	| pool |
	pool := TKTWorkerPool new.
	pool name: 'test pool'.
	pool poolMaxSize: 4.
	pool start.
	(pool future: [ 1 ]) waitForCompletion: 1 second.
	self assert: pool workers isNotEmpty
]

{ #category : 'tests' }
TKTWorkerPoolTest >> testWorkerPoolDoesNotExceedPoolSize [
	| pool |
	pool := TKTWorkerPool new.
	pool poolMaxSize: 4.
	pool start.
	((1 to: 10) collect: [ :i | pool future: [ 1 + 1 ] ])
		do: [ :future | future waitForCompletion: 1 second ].
	self assert: pool size <= 4
]

{ #category : 'tests' }
TKTWorkerPoolTest >> testWorkerPoolDoesNotExceedPoolSizeWhenSchedulingTasksInParallel [

	| pool totalTasks futures |
	pool := TKTWorkerPool new.
	pool poolMaxSize: 10.
	pool start.
	totalTasks := 0.

	futures := AtomicSharedQueue new.
	1 to: 10 do: [:i |
		futures nextPut: (pool future: [
			10 timesRepeat: [ futures nextPut: (pool future: [
					totalTasks := totalTasks + 1 ]) ] ]) ].

	[ futures isEmpty ] whileFalse: [ futures next waitForCompletion: 1 second ].

	self assert: totalTasks equals: 100.
	self assert: pool size equals: 10
]

{ #category : 'tests' }
TKTWorkerPoolTest >> testWorkerPoolStopStopsWorkers [

	| pool |
	pool := TKTWorkerPool new.
	pool poolMaxSize: 4.
	pool start.

	((1 to: 10) collect: [:i | pool future: [ 1 + 1 ] ])
		do: [ :future | future waitForCompletion: 500 milliSeconds. ].

	pool stop.

	pool workers do: [ :worker | self deny: worker isRunning ]
]

{ #category : 'tests' }
TKTWorkerPoolTest >> testWorkerPoolWorkersAreStoppedAfterPoolsCollection [

	| pool workerProcess |
	pool := TKTWorkerPool new.
	pool name: 'test pool'.
	pool poolMaxSize: 4.
	pool start.

	(pool future: [ 1 ]) waitForCompletion: 1 second.

	self assert: pool workers isNotEmpty.

	workerProcess := WeakArray with: pool workers anyOne process.

	pool := nil.
	self assertWithGarbageCollect: [ workerProcess first isNil ]
]

{ #category : 'tests' }
TKTWorkerPoolTest >> testWorkerPoolWorkersProcessesAreStoppedAfterPoolsCollection [

	| pool workerProcess |
	pool := TKTWorkerPool new.
	pool name: 'test pool'.
	pool poolMaxSize: 4.
	pool start.

	(pool future: [ 1 ]) waitForCompletion: 1 second.

	workerProcess := WeakArray with: pool workers anyOne process process.

	pool := nil.
	self assertWithGarbageCollect: [ workerProcess first isNil ]
]

{ #category : 'tests' }
TKTWorkerPoolTest >> testWorkerPoolWorkersProcessesAreTerminatedAfterPoolsCollection [

	| pool workerProcess |
	pool := TKTWorkerPool new.
	pool name: 'Test pool'.
	pool poolMaxSize: 4.
	pool start.
	(pool future: [ 1 ]) waitForCompletion: 1 second.
	workerProcess := pool workers anyOne process process.
	pool := nil.
	self assertWithGarbageCollect: [ workerProcess isTerminated ]
]
