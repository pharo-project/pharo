Class {
	#name : 'TKTCommonQueueWorkerPoolTest',
	#superclass : 'TKTTestCase',
	#category : 'TaskIt-Tests-Worker',
	#package : 'TaskIt-Tests',
	#tag : 'Worker'
}

{ #category : 'tests' }
TKTCommonQueueWorkerPoolTest >> testWorkerPoolCretesWorkersWhenExecutingATask [
	| pool |
	pool := TKTCommonQueueWorkerPool new.
	pool name: 'test pool'.
	pool poolMaxSize: 4.
	pool start.
	[
		(pool future: [ 1 ]) waitForCompletion: 1 second.
		self assert: pool workers isNotEmpty ] ensure: [ pool stop ]
]

{ #category : 'tests' }
TKTCommonQueueWorkerPoolTest >> testWorkerOfAWaitingTaskIsNotWaitingForATask [
	"The process of the worker waits for the semaphore of its task. To stop it would lose the task"

	| pool started finish future |
	pool := TKTCommonQueueWorkerPool new.
	pool poolMaxSize: 1.
	pool start.
	started := Semaphore new.
	finish := Semaphore new.
	[
		future := pool future: [
			          started signal.
			          finish wait.
			          42 ].
		self deny: (started waitTimeoutSeconds: 5).
		self deny: pool workers anyOne isWaitingForTask.
		finish signal.
		self assert: (future synchronizeTimeout: 5 seconds) equals: 42 ] ensure: [ pool stop ]
]

{ #category : 'tests' }
TKTCommonQueueWorkerPoolTest >> testWorkerPoolDoesNotExceedPoolSize [
	| pool |
	pool := TKTCommonQueueWorkerPool new.
	pool poolMaxSize: 4.
	pool start.
	[
		((1 to: 100) collect: [ :i | pool future: [ 1 + 1 ] ]) do: [ :future |
			future waitForCompletion: 5 seconds ].
		self assert: pool size <= 4 ] ensure: [ pool stop ]
]

{ #category : 'tests' }
TKTCommonQueueWorkerPoolTest >> testWorkerPoolDoesNotExceedPoolSizeWhenSchedulingTasksInParallel [
	| pool totalTasks mutex futures |
	pool := TKTCommonQueueWorkerPool new.
	pool poolMaxSize: 10.
	pool start.
	[
		totalTasks := 0.
		mutex := Mutex new.
		futures := AtomicSharedQueue new.
		1 to: 10 do: [ :i |
			futures nextPut: (pool future: [
				10 timesRepeat: [
					futures nextPut: (pool future: [ mutex critical: [ totalTasks := totalTasks + 1 ] ]) ] ]) ].
		[ futures isEmpty ] whileFalse: [ futures next waitForCompletion: 5 seconds ].
		self assert: totalTasks equals: 100.
		self assert: pool size <= 10 ]
		ensure: [ pool stop ]
]

{ #category : 'tests' }
TKTCommonQueueWorkerPoolTest >> testWorkerPoolReplacesStoppedWorkerWhenSchedulingTask [
	| pool result |
	pool := TKTCommonQueueWorkerPool new.
	pool poolMaxSize: 1.
	pool start.
	[
		(pool future: [ 1 ]) waitForCompletion: 1 second.
		self assert: pool size equals: 1.
		pool workers anyOne stop.
		result := (pool future: [ 42 ]) synchronizeTimeout: 1 second.
		self assert: result equals: 42.
		self assert: pool size equals: 1 ]
		ensure: [ pool stop ]
]

{ #category : 'tests' }
TKTCommonQueueWorkerPoolTest >> testWorkerPoolStopStopsWorkers [

	| pool |
	pool := TKTCommonQueueWorkerPool new.
	pool poolMaxSize: 4.
	pool start.

	((1 to: 10) collect: [:i | pool future: [ 1 + 1 ] ])
		do: [ :future | future waitForCompletion: 500 milliSeconds. ].

	pool stop.

	pool workers do: [ :worker | self deny: worker isRunning ]
]

{ #category : 'tests' }
TKTCommonQueueWorkerPoolTest >> testWorkerPoolWorkersAreStoppedAfterPoolsCollection [

	| pool workerProcess |
	pool := TKTCommonQueueWorkerPool new.
	pool name: 'test pool' , UUID new asString.
	pool poolMaxSize: 4.
	pool start.
	(pool future: (MessageSend receiver: self selector: #yourself))
		waitForCompletion: 1 second.
	self assert: pool workers isNotEmpty.
	workerProcess := WeakArray with: pool workers anyOne process.
	pool := nil.

	self assertWithGarbageCollect: [ workerProcess first isNil ]
]

{ #category : 'tests' }
TKTCommonQueueWorkerPoolTest >> testWorkerPoolWorkersProcessesAreStoppedAfterPoolsCollection [

	| pool workerProcess |
	pool := TKTCommonQueueWorkerPool new.
	pool name: 'Test pool' , UUID new asString.
	pool poolMaxSize: 4.
	pool start.
	(pool future: (MessageSend receiver: self selector: #yourself))
		waitForCompletion: 1 second.
	workerProcess := WeakArray with: pool workers anyOne process process.
	pool := nil.
	self assertWithGarbageCollect: [ workerProcess first isNil ]
]

{ #category : 'tests' }
TKTCommonQueueWorkerPoolTest >> testWorkerPoolWorkersProcessesAreTerminatedAfterPoolsCollection [

	| pool workerProcess |
	pool := TKTCommonQueueWorkerPool createDefault.
	(pool future: (MessageSend receiver: self selector: #yourself))
		waitForCompletion: 1 second.
	workerProcess := pool workers anyOne process process.
	pool := nil.
	self assertWithGarbageCollect: [ workerProcess isTerminated ]
]
