"
I test exceptions inside a block with a timeout.
The scenarios are in ExceptionTester.
"
Class {
	#name : 'ExceptionTimeoutTest',
	#superclass : 'TestCase',
	#category : 'System-Time-Tests',
	#package : 'System-Time-Tests'
}

{ #category : 'private' }
ExceptionTimeoutTest >> assertSuccess: anExceptionTester [
	self assert: (anExceptionTester suiteLog first endsWith: 'succeeded')
]

{ #category : 'tests' }
ExceptionTimeoutTest >> testNoTimeout [
	self assertSuccess: (ExceptionTester new runTest: #simpleNoTimeoutTest )
]

{ #category : 'tests' }
ExceptionTimeoutTest >> testTimeoutWithZeroDuration [
	self assertSuccess: (ExceptionTester new runTest: #simpleTimeoutWithZeroDurationTest )
]
