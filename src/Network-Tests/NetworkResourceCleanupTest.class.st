"
Regression tests for VM external semaphore and OS socket cleanup in SocketStream and ConnectionQueue, and bounded listener stack depth when ConnectionQueue retries a failed listen socket.
"
Class {
	#name : 'NetworkResourceCleanupTest',
	#superclass : 'TestCase',
	#category : 'Network-Tests-Kernel',
	#package : 'Network-Tests',
	#tag : 'Kernel'
}

{ #category : 'helpers' }
NetworkResourceCleanupTest >> activeExternalSemaphoreCount [

	^ ExternalSemaphoreTable externalObjects count: #isNotNil
]

{ #category : 'tests' }
NetworkResourceCleanupTest >> testConnectionQueueOverflowRejectsWithoutLeakingSemaphores [

	| probe port before queue clients |
	probe := Socket newTCP.
	probe listenOn: 0 backlogSize: 4.
	port := probe localPort.
	probe destroy.

	before := self activeExternalSemaphoreCount.
	clients := OrderedCollection new.
	queue := ConnectionQueue portNumber: port queueLength: 1.
	[
		(Delay forMilliseconds: 30) wait.
		3 timesRepeat: [
			| client |
			client := Socket newTCP.
			clients add: client.
			[ client connectTo: #[ 127 0 0 1 ] port: port waitForConnectionFor: 1 ]
				on: NetworkError
				do: [ :err | err return ] ].
		(Delay forMilliseconds: 60) wait ]
		ensure: [
			clients do: #destroy.
			queue destroy ].
	self assert: self activeExternalSemaphoreCount <= before
]

{ #category : 'tests' }
NetworkResourceCleanupTest >> testConnectionQueueRetryOnBusyPortDoesNotLeakOrGrowStack [

	| blocker port before retryQueue listenerProcess stackDepth |
	before := self activeExternalSemaphoreCount.
	blocker := Socket newTCP.
	[
		blocker listenOn: 0 backlogSize: 4.
		port := blocker localPort.
		retryQueue := ConnectionQueue portNumber: port queueLength: 1.
		[
			(Delay forMilliseconds: 80) wait.
			listenerProcess := (ConnectionQueue slotNamed: #process) read: retryQueue.
			self deny: listenerProcess isTerminated.
			stackDepth := (listenerProcess suspendedContext stackOfSize: 40) size.
			self assert: stackDepth < 15 ]
			ensure: [ retryQueue destroy ] ]
		ensure: [ blocker destroy ].
	self assert: self activeExternalSemaphoreCount <= before
]

{ #category : 'tests' }
NetworkResourceCleanupTest >> testOpenConnectionFailureUnregistersExternalSemaphores [

	| probe closedPort before |
	probe := Socket newTCP.
	probe listenOn: 0 backlogSize: 1.
	closedPort := probe localPort.
	probe destroy.

	before := self activeExternalSemaphoreCount.
	self
		should: [
			SocketStream
				openConnectionToHost: #[ 127 0 0 1 ]
				port: closedPort
				timeout: 1 ]
		raise: Error.
	self assert: self activeExternalSemaphoreCount <= before
]

{ #category : 'tests' }
NetworkResourceCleanupTest >> testSocketStreamCloseDestroysSocketWhenFlushRaisesError [

	| before socket stream |
	before := self activeExternalSemaphoreCount.
	socket := Socket newTCP.
	stream := SocketStream on: socket.
	stream shouldSignal: true.
	stream nextPutAll: 'buffered bytes on unconnected socket'.
	[ stream close ]
		on: NetworkError
		do: [ :err | err return ].
	self deny: socket isValid.
	self assert: self activeExternalSemaphoreCount <= before
]
