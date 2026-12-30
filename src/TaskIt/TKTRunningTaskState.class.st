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

	| process exception waitList |

	aTaskExecution setCancelStateWithReason: aReason.
	process := aTaskExecution executionProcess.
	exception := TKTCancelledTaskException new
		             messageText: aReason;
		             yourself.
	process isWaiting ifFalse: [ ^ process signalException: exception ].

	"As in Process>>terminate, skip the release in Semaphore>>critical:
	if the process never acquired the lock."
	waitList := process suspend.
	process suspendedContext:
		(waitList handleProcessTerminationOfWaitingContext: process suspendedContext).
	process signalException: exception.
	waitList ifNotNil: [ process resume ]
]

{ #category : 'testing' }
TKTRunningTaskState >> isRunning [

	^ true
]

{ #category : 'executing' }
TKTRunningTaskState >> performTaskExecution: aTaskExecution [

	self error: 'task is already running'
]
