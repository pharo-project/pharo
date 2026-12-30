"
Regression tests for /bytes/0, /random/0, negative and oversized counts, and bounded /echo?delay=<n> in ZnDefaultServerDelegate.
"
Class {
	#name : 'ZnDefaultServerDelegateGuardTest',
	#superclass : 'TestCase',
	#category : 'Zinc-Tests-Base',
	#package : 'Zinc-Tests',
	#tag : 'Base'
}

{ #category : 'tests' }
ZnDefaultServerDelegateGuardTest >> testBytesZeroNegativeValidAndOversized [

	| delegate zeroResponse oneResponse negativeResponse oversizedResponse |
	delegate := ZnDefaultServerDelegate new.
	zeroResponse := delegate handleRequest: (ZnRequest get: '/bytes/0' asZnUrl).
	self assert: zeroResponse isSuccess.
	self assert: zeroResponse entity bytes equals: #[ ].

	oneResponse := delegate handleRequest: (ZnRequest get: '/bytes/1' asZnUrl).
	self assert: oneResponse isSuccess.
	self assert: oneResponse entity bytes equals: #[ 10 ].

	negativeResponse := delegate handleRequest: (ZnRequest get: '/bytes/-5' asZnUrl).
	self assert: negativeResponse code equals: 400.

	oversizedResponse := ZnOptions globalDefault clone
		                     at: #maximumEntitySize put: 1024;
		                     conditionallyDuring: [
			                     delegate handleRequest: (ZnRequest get: '/bytes/2048' asZnUrl) ].
	self assert: oversizedResponse code equals: 400
]

{ #category : 'tests' }
ZnDefaultServerDelegateGuardTest >> testEchoDelayRejectsNegativeAndExcessiveDelays [

	| delegate negativeResponse excessiveResponse okResponse |
	delegate := ZnDefaultServerDelegate new.
	negativeResponse := delegate handleRequest: (ZnRequest get: '/echo?delay=-1' asZnUrl).
	self assert: negativeResponse code equals: 400.

	excessiveResponse := delegate handleRequest: (ZnRequest get: '/echo?delay=86400' asZnUrl).
	self assert: excessiveResponse code equals: 400.

	okResponse := delegate handleRequest: (ZnRequest get: '/echo?delay=0' asZnUrl).
	self assert: okResponse isSuccess
]

{ #category : 'tests' }
ZnDefaultServerDelegateGuardTest >> testRandomZeroNegativeValidAndOversized [

	| delegate zeroResponse smallResponse negativeResponse oversizedResponse |
	delegate := ZnDefaultServerDelegate new.
	zeroResponse := delegate handleRequest: (ZnRequest get: '/random/0' asZnUrl).
	self assert: zeroResponse isSuccess.
	self assert: zeroResponse contents equals: ''.

	smallResponse := delegate handleRequest: (ZnRequest get: '/random/8' asZnUrl).
	self assert: smallResponse isSuccess.
	self assert: smallResponse contents size equals: 8.

	negativeResponse := delegate handleRequest: (ZnRequest get: '/random/-1' asZnUrl).
	self assert: negativeResponse code equals: 400.

	oversizedResponse := ZnOptions globalDefault clone
		                     at: #maximumEntitySize put: 1024;
		                     conditionallyDuring: [
			                     delegate handleRequest: (ZnRequest get: '/random/2048' asZnUrl) ].
	self assert: oversizedResponse code equals: 400
]
