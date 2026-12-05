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

{ #category : 'tests' }
ClyParametrizedMockTest >> testNumberIsPositive [

	self assert: number > 0
]

{ #category : 'tests' }
ClyParametrizedMockTest >> testNumberIsSet [

	self assert: number isInteger
]
