"
ZdcSecureSocketStreamTests tests ZdcSecureSocketStream 
"
Class {
	#name : 'ZdcSecureSocketStreamTest',
	#superclass : 'TestCase',
	#category : 'Zodiac-Tests',
	#package : 'Zodiac-Tests'
}

{ #category : 'private' }
ZdcSecureSocketStreamTest >> isNativeSSLPluginPresent [
	"Return whether the SSL VM plugin can be instanciated and intialized."

	^ [ ZdcPluginSSLSession new destroy. true ]
			on: ZdcPluginMissing
			do: [ false ]
]

{ #category : 'tests' }
ZdcSecureSocketStreamTest >> testConnectResetsDecryptedBufferAndClearsConnectingOnError [

	| probeClass sessionClass stream buf |
	sessionClass := Object newAnonymousSubclass.
	sessionClass addInstVarNamed: 'connectResult'.
	sessionClass addInstVarNamed: 'emitted'.
	sessionClass
		compile: 'connectResult: r connectResult := r';
		compile: 'connect: src from: start to: stop into: dst ^ connectResult';
		compile: 'decrypt: src from: start to: stop into: dst
			emitted == true ifTrue: [ ^ 0 ].
			emitted := true.
			1 to: 6 do: [ :i | dst at: i put: i ].
			^ 6';
		compile: 'isConnected ^ false';
		compile: 'destroy ^ self'.
	probeClass := ZdcSecureSocketStream newAnonymousSubclass.
	probeClass
		compile: 'fillEncryptedBytes: bytes startingAt: offset count: count ^ 0';
		compile: 'socketIsConnected ^ true';
		compile: 'socketClose ^ self'.
	stream := probeClass on: Object new.
	stream instVarNamed: 'sslSession' put: (sessionClass new
		instVarNamed: 'connectResult' put: -3;
		yourself).
	[
		buf := ByteArray new: 2.
		self assert: (stream fillBytes: buf startingAt: 1 count: 2) equals: 2.
		self assert: stream isDataAvailable.
		self
			should: [ stream connect ]
			raise: Error
			whoseDescriptionIncludes: 'connect failed'
			description: 'Failed connect must signal an SSL exception'.
		self deny: stream isConnected.
		self deny: stream isDataAvailable ]
		ensure: [ stream close ]
]

{ #category : 'tests' }
ZdcSecureSocketStreamTest >> testFillBytesHonorsCountAndBuffersOverflow [

	| probeClass sessionClass stream session buf1 buf2 buf3 |
	sessionClass := Object newAnonymousSubclass.
	sessionClass addInstVarNamed: 'emitted'.
	sessionClass
		compile: 'decrypt: src from: start to: stop into: dst
			emitted == true ifTrue: [ ^ 0 ].
			emitted := true.
			1 to: 10 do: [ :i | dst at: i put: i ].
			^ 10';
		compile: 'encrypt: src from: start to: stop into: dst
			1 to: stop - start + 1 do: [ :i | dst at: i put: 16rAA ].
			^ stop - start + 1';
		compile: 'isConnected ^ true';
		compile: 'destroy ^ self'.
	probeClass := ZdcSecureSocketStream newAnonymousSubclass.
	probeClass
		compile: 'fillEncryptedBytes: bytes startingAt: offset count: count ^ 0';
		compile: 'flushEncryptedBytes: bytes startingAt: offset count: count ^ count';
		compile: 'socketIsConnected ^ true';
		compile: 'socketClose ^ self'.
	session := sessionClass new.
	stream := probeClass on: Object new.
	stream instVarNamed: 'sslSession' put: session.
	[
		buf1 := ByteArray new: 8.
		self assert: (stream fillBytes: buf1 startingAt: 2 count: 4) equals: 4.
		self assert: buf1 equals: #[ 0 1 2 3 4 0 0 0 ].
		self assert: stream isDataAvailable.
		stream flushBytes: #[ 99 98 97 ] startingAt: 1 count: 3.
		buf2 := ByteArray new: 4.
		self assert: (stream fillBytes: buf2 startingAt: 1 count: 4) equals: 4.
		self assert: buf2 equals: #[ 5 6 7 8 ].
		buf3 := ByteArray new: 4.
		self assert: (stream fillBytes: buf3 startingAt: 1 count: 4) equals: 2.
		self assert: buf3 equals: #[ 9 10 0 0 ] ]
		ensure: [ stream close ]
]

{ #category : 'tests' }
ZdcSecureSocketStreamTest >> testFillBytesSignalsOnNegativeDecryptError [

	| probeClass sessionClass stream buf |
	sessionClass := Object newAnonymousSubclass.
	sessionClass addInstVarNamed: 'code'.
	sessionClass
		compile: 'code: anInteger code := anInteger';
		compile: 'decrypt: src from: start to: stop into: dst
			stop = 0 ifTrue: [ ^ 0 ].
			^ code';
		compile: 'isConnected ^ true';
		compile: 'destroy ^ self'.
	probeClass := ZdcSecureSocketStream newAnonymousSubclass.
	probeClass
		compile: 'fillEncryptedBytes: bytes startingAt: offset count: count ^ 5';
		compile: 'socketIsConnected ^ true';
		compile: 'socketClose ^ self'.
	stream := probeClass on: Object new.
	stream instVarNamed: 'sslSession' put: (sessionClass new code: -2; yourself).
	buf := ByteArray new: 16.
	[
		self
			should: [ stream fillBytes: buf startingAt: 1 count: 16 ]
			raise: Error
			whoseDescriptionIncludes: 'decrypt failed'
			description: 'Negative SSL decrypt code < -1 must signal an SSL exception'.
		stream instVarNamed: 'sslSession' put: (sessionClass new code: -1; yourself).
		self assert: (stream fillBytes: buf startingAt: 1 count: 16) equals: 0 ]
		ensure: [ stream close ]
]

{ #category : 'tests' }
ZdcSecureSocketStreamTest >> testIsNativeSSLPluginPresent [
	"This test succeeds when the SSL VM plugin can be instantiated and intialized."

	self
		assert: self isNativeSSLPluginPresent
		description: 'It seems that the native VM SSL plugin cannot be instantiated and initialized. (VM plugin missing ? OS libraries missing ?)'
]

{ #category : 'tests' }
ZdcSecureSocketStreamTest >> testPlain [
	| query stream request response |
	self isNativeSSLPluginPresent ifFalse: [ ^ self ].
	query := 'Smalltalk'.
	stream := ZdcSecureSocketStream openConnectionToHostNamed: 'duckduckgo.com' port: 443.
	request := nil.
	response := [
		request := String streamContents: [ :out |
			out << 'GET /?q=' << query << ' HTTP/1.1' << String crlf.
			out << 'Host: duckduckgo.com' << String crlf.
			out << 'Connection: close' << String crlf.
			out << String crlf ].
		stream connect.
		stream nextPutAll: request asByteArray.
		stream flush.
		stream upToEnd asString.
	] ensure: [ stream close ].
	self assert: (response includesSubstring: '200 OK').
	self assert: (response includesSubstring: 'Duck').
	self assert: (response includesSubstring: query)
]
