Class {
	#name : 'TKTTaskTimeoutTest',
	#superclass : 'TKTTestCase',
	#category : 'TaskIt-Tests-Kernel',
	#package : 'TaskIt-Tests',
	#tag : 'Kernel'
}

{ #category : 'tests' }
TKTTaskTimeoutTest >> testAnErrorEndsATaskBeforeReuse [

	| execution runner handler |

	runner := TKTLocalProcessTaskRunner new.
	handler := TKTTestExceptionHandler new.
	runner exceptionHandler: handler.
	execution := [ Error signal ] asTask scheduleTaskExecutionFor: runner.
	runner scheduleTaskExecution: execution.
	self assert: handler error class equals: Error.
	self assert: runner isFree.
	self deny: execution isRunning.
	self assert: execution isFinished
]

{ #category : 'tests' }
TKTTaskTimeoutTest >> testTaskDoesNotTimeoutIfTaskExecutionIsShorter [

	| runner finished |

	finished := false.
	runner := TKTLocalProcessTaskRunner new.
	runner exceptionHandler: (TKTTestExceptionHandler new).

	runner schedule: [ 10 milliSeconds wait. finished := true ] asTask timeout: 50 milliSeconds.

	self assert: runner exceptionHandler error equals: nil.
	self assert: finished
]

{ #category : 'tests' }
TKTTaskTimeoutTest >> testTaskTimeoutIfTaskExecutionIsLonger [
	| runner |
	runner := TKTLocalProcessTaskRunner new.
	runner exceptionHandler: TKTTestExceptionHandler new.
	runner schedule: [ 50 milliSeconds wait ] asTask timeout: 10 milliSeconds.
	self assert: (runner exceptionHandler error isKindOf: TKTCancelledTaskException)
]

{ #category : 'tests' }
TKTTaskTimeoutTest >> testTimeoutDoesNotReleaseAMutexHeldByAnotherProcess [

	| mutex worker handler next |

	mutex := Mutex new.
	worker := TKTWorker new.
	handler := TKTTestExceptionHandler new.
	worker exceptionHandler: handler.
	worker start.
	[
		mutex critical: [
			worker schedule: [ mutex critical: [ ] ] asTask timeout: 50 milliSeconds.
			next := worker future: [ handler error class ].
			self assert: (next synchronizeTimeout: 2 seconds) equals: TKTCancelledTaskException.
			self deny: mutex semaphore isSignaled ]
	] ensure: [ worker stop ]
]

{ #category : 'tests' }
TKTTaskTimeoutTest >> testTimeoutReleasesAWorkerThatWaitsOnASemaphore [

	| worker gate next handler |

	worker := TKTWorker new.
	handler := TKTTestExceptionHandler new.
	gate := Semaphore new.
	worker exceptionHandler: handler.
	worker start.
	[
		worker schedule: [ gate wait ] asTask timeout: 50 milliSeconds.
		next := worker future: [ 42 ].
		self assert: (next synchronizeTimeout: 2 seconds) equals: 42.
		self assert: handler error class equals: TKTCancelledTaskException
	] ensure: [ gate signal. worker stop ]
]
