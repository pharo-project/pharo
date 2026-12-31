"
SUnit tests for sockets
"
Class {
	#name : 'TCPSocketTest',
	#superclass : 'TestCase',
	#instVars : [
		'listenerSocket',
		'clientSocket',
		'serverSocket'
	],
	#category : 'Network-Tests-Kernel',
	#package : 'Network-Tests',
	#tag : 'Kernel'
}

{ #category : 'testing' }
TCPSocketTest >> expectedFailures [
	"The stock VM passes testLingerOption on Windows. See pharo-project/pharo-vm#1247."

	OSPlatform current isWindows ifTrue: [ ^ super expectedFailures ].
	^ super expectedFailures copyWith: #testLingerOption
]

{ #category : 'setup' }
TCPSocketTest >> listenerAddress [
	^NetNameResolver loopBackAddress
]

{ #category : 'setup' }
TCPSocketTest >> listenerPort [
	^ listenerSocket localPort
]

{ #category : 'running' }
TCPSocketTest >> setUp [
	super setUp.
	listenerSocket := Socket newTCP listenOn: 0 backlogSize: 4 interface: self listenerAddress
]

{ #category : 'running' }
TCPSocketTest >> tearDown [

	listenerSocket ifNotNil:[listenerSocket destroy].
	clientSocket ifNotNil:[clientSocket destroy].
	serverSocket ifNotNil:[serverSocket destroy].
	super tearDown
]

{ #category : 'tests' }
TCPSocketTest >> testClientConnect [
	"Tests a client socket connection"

	clientSocket := Socket newTCP.
	clientSocket connectTo: self listenerAddress port: self listenerPort.
	clientSocket waitForConnectionFor: 2.
	self assert: clientSocket isConnected
]

{ #category : 'tests' }
TCPSocketTest >> testDataReceive [
	"Test data transfer and related methods"

	self testDataSending.
	"It can take a tad for the status change to be visible"
	(Delay forMilliseconds: 200) wait.
	self assert: serverSocket dataAvailable.
	self assert: serverSocket receiveData equals: 'Hello World'.
	self deny: serverSocket dataAvailable
]

{ #category : 'tests' }
TCPSocketTest >> testDataSending [
	"Test data transfer and related methods"

	self testServerAccept.
	clientSocket sendData: 'Hello World'.
	clientSocket waitForSendDoneFor: 2.
	self assert: clientSocket sendDone
]

{ #category : 'tests' }
TCPSocketTest >> testLingerOption [

	clientSocket := Socket newTCP.
	clientSocket setOption: 'SO_LINGER' value: 5.
	self assert: (clientSocket getOption: 'SO_LINGER') equals: #( 0 5 ).
	clientSocket setOption: 'SO_LINGER' value: 0.
	self assert: (clientSocket getOption: 'SO_LINGER') equals: #( 0 0 )
]

{ #category : 'tests' }
TCPSocketTest >> testLocalAddress [
	"Tests the various localAddress values for sockets"

	self testServerAccept.
	self assert: (SocketAddress fromOldByteAddress: listenerSocket localAddress) equals: self listenerAddress.
	self assert: (SocketAddress fromOldByteAddress: clientSocket localAddress) equals: self listenerAddress.
	self assert: (SocketAddress fromOldByteAddress: serverSocket localAddress) equals: self listenerAddress
]

{ #category : 'tests' }
TCPSocketTest >> testLocalPort [
	"Tests the various localPort values for sockets"

	self testServerAccept.
	self assert: listenerSocket localPort > 0.
	self assert: listenerSocket localPort equals: self listenerPort.
	self assert: clientSocket localPort > 0.
	self assert: serverSocket localPort > 0
]

{ #category : 'tests' }
TCPSocketTest >> testReceiveBufferSizeWithHexadecimalValue [
	"The OS can adjust the buffer size. Compare two requests for the same size."

	<expectedFailure>
	| decimalSize hexadecimalSize |
	clientSocket := Socket newTCP.
	serverSocket := Socket newTCP.
	self assert: (clientSocket setOption: 'SO_RCVBUF' value: 2048) first equals: 0.
	self assert: (serverSocket setOption: 'SO_RCVBUF' value: '0x800') first equals: 0.
	decimalSize := clientSocket getOption: 'SO_RCVBUF'.
	hexadecimalSize := serverSocket getOption: 'SO_RCVBUF'.
	self assert: decimalSize first equals: 0.
	self assert: hexadecimalSize equals: decimalSize
]

{ #category : 'tests' }
TCPSocketTest >> testRemoteAddress [
	"Tests the various remoteAddress values for sockets"

	self testServerAccept.
	self assert: listenerSocket remoteAddress equals: #[0 0 0 0].
	self assert: (SocketAddress fromOldByteAddress: clientSocket remoteAddress) equals: self listenerAddress.
	self assert: (SocketAddress fromOldByteAddress: serverSocket remoteAddress) equals: self listenerAddress
]

{ #category : 'tests' }
TCPSocketTest >> testRemotePort [
	"Tests the various remoteAddress values for sockets"

	self testServerAccept.
	self assert: listenerSocket remotePort equals: 0.
	self assert: clientSocket remotePort equals: self listenerPort.
	self assert: serverSocket remotePort > 0
]

{ #category : 'tests' }
TCPSocketTest >> testServerAccept [
	"Tests a server-side accept"

	self testClientConnect.
	serverSocket := listenerSocket waitForAcceptFor: 2.
	self assert: serverSocket isNotNil.
	self assert: serverSocket isConnected
]

{ #category : 'tests' }
TCPSocketTest >> testWaitForSendDoneAnswerStatus [
	"test there is a boolean answer when calling waitForSendDoneFor: (as expected by zinc)"
	| done |

	self testServerAccept.
	clientSocket sendData: 'Hello World'.
	done := clientSocket waitForSendDoneFor: 2.
	self assert: done
]
