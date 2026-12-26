"
I represent a running task. A running task cannot be asked to be executed while it is running. Cancelling a running task will throw an exception and interrupt its execution.
"
Class {
	#name : 'TKTRunningTaskState',
	#superclass : 'TKTTaskState',
	#category : 'TaskIt-Kernel',
	#package : 'TaskIt',
	#tag : 'Kernel'
}

{ #category : 'cancelling' }
TKTRunningTaskState >> cancelTaskExecution: aTaskExecution reason: aReason [

	"Wake a task that waits on a semaphore when the timeout expires."

	aTaskExecution setCancelStateWithReason: aReason.
	aTaskExecution executionProcess signalException:
		(TKTCancelledTaskException new messageText: aReason; yourself)
]

{ #category : 'testing' }
TKTRunningTaskState >> isRunning [

	^ true
]

{ #category : 'executing' }
TKTRunningTaskState >> performTaskExecution: aTaskExecution [

	self error: 'task is already running'
]
