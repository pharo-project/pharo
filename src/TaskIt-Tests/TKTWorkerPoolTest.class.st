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
	[
		pool schedule: (TKTTask valuable: [ Semaphore new wait ]).
		doneSemaphore := Semaphore new.
		pool schedule: (TKTTask valuable: [ doneSemaphore signal ]).
		doneSemaphore waitTimeoutMilliseconds: 5000.
		pool priority: newPriority.
		self assert: pool priority equals: newPriority.
		pool workers do: [ :each |
			workerProcess := each process process.
			self assert: workerProcess priority equals: newPriority ] ]
		ensure: [ pool stop ]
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
	[
		pool schedule: (TKTTask valuable: [ Semaphore new wait ]).
		doneSemaphore := Semaphore new.
		pool schedule: (TKTTask valuable: [ doneSemaphore signal ]).
		doneSemaphore waitTimeoutMilliseconds: 5000.
		pool workers do: [ :each |
			workerProcess := each process process.
			self assert: workerProcess priority equals: initialPriority ] ]
		ensure: [ pool stop ]
]

{ #category : 'tests' }
TKTWorkerPoolTest >> testWorkerPoolCretesWorkersWhenExecutingATask [
	| pool |
	pool := TKTWorkerPool new.
	pool name: 'test pool'.
	pool poolMaxSize: 4.
	pool start.
	[
		(pool future: [ 1 ]) waitForCompletion: 5 seconds.
		self assert: pool workers isNotEmpty ]
		ensure: [ pool stop ]
]

{ #category : 'tests' }
TKTWorkerPoolTest >> testWorkerPoolDoesNotExceedPoolSize [
	| pool |
	pool := TKTWorkerPool new.
	pool poolMaxSize: 4.
	pool start.
	[
		((1 to: 10) collect: [ :i | pool future: [ 1 + 1 ] ])
			do: [ :future | future waitForCompletion: 5 seconds ].
		self assert: pool size <= 4 ]
		ensure: [ pool stop ]
]

{ #category : 'tests' }
TKTWorkerPoolTest >> testWorkerPoolDoesNotExceedPoolSizeWhenSchedulingTasksInParallel [

	| pool totalTasks mutex futures |
	pool := TKTWorkerPool new.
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
		self assert: pool size equals: 10 ]
		ensure: [ pool stop ]
]

{ #category : 'tests' }
TKTWorkerPoolTest >> testWorkerPoolReturnsWorkersWhenScheduledTasksFail [

	| handler pool secondStarted secondCompleted runningStarted cancelledHandler cancelledExecution recoveryDone |
	handler := TKTTestExceptionHandler new.
	secondStarted := Semaphore new.
	secondCompleted := Semaphore new.
	pool := TKTWorkerPool new.
	pool poolMaxSize: 1.
	pool start.
	[
		(pool future: [ true ]) waitForCompletion: 500 milliSeconds.
		pool workers anyOne exceptionHandler: handler.
		"Failing timed task must transition to finished so its watchdog does not cancel the next task on the reused worker."
		pool schedule: [ Error signal: 'boom' ] asTask timeout: 60 milliSeconds.
		pool schedule: [
			secondStarted signal.
			(Delay forMilliseconds: 120) wait.
			secondCompleted signal ].
		self deny: (secondStarted waitTimeoutMilliseconds: 500).
		self deny: (secondCompleted waitTimeoutMilliseconds: 500).
		self assert: handler error isNotNil.
		self assert: handler error messageText equals: 'boom'.
		self assert: pool isFree.

		runningStarted := Semaphore new.
		recoveryDone := Semaphore new.
		cancelledHandler := TKTTestExceptionHandler new.
		pool workers anyOne exceptionHandler: cancelledHandler.
		cancelledExecution := TKTTaskExecution new.
		cancelledExecution task: ([
			runningStarted signal.
			[ true ] whileTrue: [ Processor yield ] ] asTask).
		pool scheduleTaskExecution: cancelledExecution.
		self deny: (runningStarted waitTimeoutMilliseconds: 500).
		self assert: cancelledExecution isRunning.
		cancelledExecution cancelWithReason: 'cancelled while running'.
		pool schedule: [ recoveryDone signal ].
		self deny: (recoveryDone waitTimeoutMilliseconds: 500).
		self assert: (cancelledHandler error isKindOf: TKTCancelledTaskException).
		self deny: cancelledExecution isRunning.
		self deny: cancelledExecution isFinished ]
		ensure: [ pool stop ]
]

{ #category : 'tests' }
TKTWorkerPoolTest >> testWorkerPoolStopStopsWorkers [

	| pool workers |
	pool := TKTWorkerPool new.
	pool poolMaxSize: 4.
	pool start.
	[
		((1 to: 10) collect: [ :i | pool future: [ 1 + 1 ] ])
			do: [ :future | future waitForCompletion: 5 seconds ].
		workers := pool workers ]
		ensure: [ pool stop ].

	self assert: workers isNotEmpty.
	workers do: [ :worker | self deny: worker isRunning ]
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
