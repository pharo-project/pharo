"
I am a parametrized test case for PaHistoryTest. My matrix has three cases: number is 1, 2 or 3. These parameters are blocks, as they can be in a real matrix.
"
Class {
	#name : 'PaHistoryMockTest',
	#superclass : 'ParametrizedTestCase',
	#instVars : [
		'number'
	],
	#category : 'SUnit-Tests-Parametrized',
	#package : 'SUnit-Tests',
	#tag : 'Parametrized'
}

{ #category : 'building suites' }
PaHistoryMockTest class >> testParameters [

	^ ParametrizedTestMatrix new
		  forSelector: #number addOptions: { [ 1 ]. [ 2 ]. [ 3 ] };
		  yourself
]

{ #category : 'accessing' }
PaHistoryMockTest >> number: anInteger [

	number := anInteger
]

{ #category : 'mocked tests' }
PaHistoryMockTest >> numberIsOdd [
	"I fail for the second case. My name does not start with test, so that only PaHistoryTest runs me."

	self assert: number odd
]

{ #category : 'tests' }
PaHistoryMockTest >> testNumberIsSet [

	self assert: number isInteger
]
