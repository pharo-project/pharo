"
I am an asynchronous call to an external function. I reference the function to call and the arguments of the call.
The function execution will happen in a separate thread, and meanwhile the current Pharo process is suspended without suspending the entire VM thread.

For this purpose, I have a semaphore that is handed out to the primitive that executes the function.
Upon the return of the primitive (i.e., when the function execution finished is scheduled), I wait at the semaphore.
When the function execution is managed and finishes, the threaded FFI plugin will signal the semaphore and the calling Pharo process will be re-scheduled to be run.
"
Class {
	#name : 'TFExternalAsyncCall',
	#superclass : 'Object',
	#instVars : [
		'function',
		'semaphore',
		'arguments',
		'parameterArray',
		'index'
	],
	#category : 'UnifiedFFI-Base',
	#package : 'UnifiedFFI',
	#tag : 'Base'
}

{ #category : 'instance creation' }
TFExternalAsyncCall class >> forFunction: aTFExternalFunction [

	^ self basicNew
		function: aTFExternalFunction;
		initialize;
		yourself
]

{ #category : 'operations' }
TFExternalAsyncCall >> abandonTask: aTaskAddress on: aRunner [
	"My process is leaving before the result was read. The worker still has the task: it makes the call,
	signals my semaphore, and only then may the task be freed. So I keep that semaphore, I give whoever
	cleans up after me a new one, and a process of its own frees the task when the call has ended.
	Until then the function may read and write what its arguments point at. They are addresses, and the
	objects there are held by the frames that are about to be left: that process holds on to them."

	| signaledByTheWorker held |
	signaledByTheWorker := self semaphore.
	semaphore := self newSemaphore.
	held := self heldByTheCallersOf: thisContext.
	[
		signaledByTheWorker wait.
		aRunner readReturnValueFromTask: aTaskAddress.
		Smalltalk unregisterExternalObject: signaledByTheWorker.
		held := nil.
		parameterArray := nil
	] forkAt: Processor activePriority named: 'abandoned FFI callout'
]

{ #category : 'operations' }
TFExternalAsyncCall >> cleanUp [
	self deregisterSemaphore
]

{ #category : 'private - semaphore' }
TFExternalAsyncCall >> deregisterSemaphore [

	Smalltalk unregisterExternalObject: self semaphore
]

{ #category : 'operations' }
TFExternalAsyncCall >> doExecuteOn: aRunner [

	| aTaskAddress |

	aTaskAddress := aRunner
		executeFunction: function
		withArguments: parameterArray
		usingSemaphore: self semaphoreIndex.

	^ [
		| result |
		"I check if the semaphore is already signaled, because doing it in this way
		is thousands of times faster than just executing the wait.
		I think is a bug in the VM"
		self semaphore isSignaled
			ifFalse: [ self semaphore wait ].

		result := aRunner readReturnValueFromTask: aTaskAddress.
		"Reading the result frees the task"
		aTaskAddress := nil.
		result ]
			ifCurtailed: [ aTaskAddress ifNotNil: [ self abandonTask: aTaskAddress on: aRunner ] ]
]

{ #category : 'operations' }
TFExternalAsyncCall >> executeOn: aRunner [
	"Performs a callout using the asynchronous threaded FFI plugin.
	 This method schedules the execution of a function in the threaded FFI plugin and
	 then waits for its result in a semaphore.
	 When the semaphore is signaled, the result is available in an external value holder
	 from where the value is read.
	 This method contains some boilerplate code to allocate and release external
	 value holders for the arguments and the return value."

	^ [
			self prepareExecution.
			self doExecuteOn: aRunner ]
		ensure: [
			self cleanUp ]
]

{ #category : 'accessing' }
TFExternalAsyncCall >> function [
	^ function
]

{ #category : 'accessing' }
TFExternalAsyncCall >> function: anObject [
	function := anObject
]

{ #category : 'private' }
TFExternalAsyncCall >> heldByTheCallersOf: aContext [
	"The receivers, arguments and temporaries of the frames below aContext. The values and not the
	frames, which hold nothing any more once they have been left."

	| held context |
	held := OrderedCollection new.
	context := aContext sender.
	[ context isNil ] whileFalse: [
		held add: context receiver.
		1 to: context stackPtr do: [ :stackIndex | held add: (context at: stackIndex) ].
		context := context sender ].
	^ held
]

{ #category : 'initialization' }
TFExternalAsyncCall >> initialize [
	semaphore := Semaphore new
]

{ #category : 'private - semaphore' }
TFExternalAsyncCall >> newSemaphore [

	^ Semaphore new
]

{ #category : 'accessing' }
TFExternalAsyncCall >> parameters [
	^ arguments
]

{ #category : 'accessing' }
TFExternalAsyncCall >> parameters: anObject [
	arguments := anObject
]

{ #category : 'operations' }
TFExternalAsyncCall >> prepareExecution [
	self validateFunction.

	parameterArray := arguments asArray.

	self registerSemaphore
]

{ #category : 'private - semaphore' }
TFExternalAsyncCall >> registerSemaphore [

	index := Smalltalk registerExternalObject: self semaphore
]

{ #category : 'accessing' }
TFExternalAsyncCall >> semaphore [

	^ semaphore
]

{ #category : 'accessing' }
TFExternalAsyncCall >> semaphoreIndex [
	^ index
]

{ #category : 'private - validation' }
TFExternalAsyncCall >> validateFunction [

	function validate
]
