"
I am a trait implementing the main behavior of a task executor. That is, an object that knows how to execute a task and handle its unhandled exceptions using an exception handler
"
Trait {
	#name : 'TTaskExecutor',
	#category : 'TaskIt-Kernel',
	#package : 'TaskIt',
	#tag : 'Kernel'
}

{ #category : 'testing' }
TTaskExecutor classSide >> isDebuggingCompatible [
	^ false
]

{ #category : 'accessing' }
TTaskExecutor >> exceptionHandler [

	self shouldBeImplemented
]

{ #category : 'executing' }
TTaskExecutor >> executeTask: aTaskExecution [

	self noteBusy.
	[ [ aTaskExecution noteRunningOn: self.
	    aTaskExecution value ]
		on: Error
		do: [ :error | self exceptionHandler handleException: error ] ]
		ensure: [ self noteFree ]
]

{ #category : 'testing' }
TTaskExecutor >> isDebuggingCompatible [
	^ false
]

{ #category : 'accessing' }
TTaskExecutor >> noteBusy [

	self shouldBeImplemented
]

{ #category : 'accessing' }
TTaskExecutor >> noteFree [

	self shouldBeImplemented
]
