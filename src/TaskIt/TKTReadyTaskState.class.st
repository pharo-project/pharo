"
I represent a ready to run task. A ready task will start running when asked, or be cancelled immediately if cancelled.
"
Class {
	#name : 'TKTReadyTaskState',
	#superclass : 'TKTTaskState',
	#category : 'TaskIt-Kernel',
	#package : 'TaskIt',
	#tag : 'Kernel'
}

{ #category : 'cancelling' }
TKTReadyTaskState >> cancelTaskExecution: aTaskExecution reason: aReason [

	aTaskExecution setCancelStateWithReason: aReason
]

{ #category : 'executing' }
TKTReadyTaskState >> performTaskExecution: aTaskExecution [

	aTaskExecution setRunningState.
	[ aTaskExecution doExecuteTask ] ensure: [
		"A timer must not cancel the next task on this worker."
		aTaskExecution isRunning ifTrue: [ aTaskExecution setFinishedState ] ]
]
