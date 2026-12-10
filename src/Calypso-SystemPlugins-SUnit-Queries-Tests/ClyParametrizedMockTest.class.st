"
I am a parametrized test case that ClyRunTestsFromMethodsCommandTest runs: my matrix has two cases.
"
Class {
	#name : 'ClyParametrizedMockTest',
	#superclass : 'ParametrizedTestCase',
	#instVars : [
		'number'
	],
	#category : 'Calypso-SystemPlugins-SUnit-Queries-Tests',
	#package : 'Calypso-SystemPlugins-SUnit-Queries-Tests'
}

{ #category : 'building suites' }
ClyParametrizedMockTest class >> testParameters [

	^ ParametrizedTestMatrix new
		  forSelector: #number addOptions: #( 1 2 );
		  yourself
]

{ #category : 'accessing' }
ClyParametrizedMockTest >> number: anInteger [

	number := anInteger
]

{ #category : 'mocked tests' }
ClyParametrizedMockTest >> numberIsOne [
	"I fail for the second case. My name does not start with test, so that only ClyRunTestsFromMethodsCommandTest runs me."

	self assert: number equals: 1
]

{ #category : 'tests' }
ClyParametrizedMockTest >> testNumberIsPositive [

	self assert: number > 0
]

{ #category : 'tests' }
ClyParametrizedMockTest >> testNumberIsSet [

	self assert: number isInteger
]
