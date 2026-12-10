"
I am an abstract and parametrized test case for SycRunTestCommandTest. My matrix has two cases: number is 1 or 2. I have two subclasses, so my test runs four times.
"
Class {
	#name : 'SycAbstractMockTest',
	#superclass : 'ParametrizedTestCase',
	#instVars : [
		'number'
	],
	#category : 'SystemCommands-MethodCommands-Tests-TestData',
	#package : 'SystemCommands-MethodCommands-Tests',
	#tag : 'TestData'
}

{ #category : 'testing' }
SycAbstractMockTest class >> isAbstract [

	^ self = SycAbstractMockTest
]

{ #category : 'building suites' }
SycAbstractMockTest class >> testParameters [

	^ ParametrizedTestMatrix new
		  forSelector: #number addOptions: #( 1 2 );
		  yourself
]

{ #category : 'mocked tests' }
SycAbstractMockTest >> alwaysFails [
	"My name does not start with test, so that only SycRunTestCommandTest runs me."

	self fail
]

{ #category : 'accessing' }
SycAbstractMockTest >> number: anInteger [

	number := anInteger
]
