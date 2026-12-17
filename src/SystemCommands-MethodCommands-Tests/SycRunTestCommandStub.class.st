"
I keep what I am asked to show instead of showing it, so that tests can check it: the test results, and the failing cases that the dialog proposes.
"
Class {
	#name : 'SycRunTestCommandStub',
	#superclass : 'SycRunTestCommand',
	#instVars : [
		'notifiedResults',
		'proposedCases'
	],
	#category : 'SystemCommands-MethodCommands-Tests-TestData',
	#package : 'SystemCommands-MethodCommands-Tests',
	#tag : 'TestData'
}

{ #category : 'execution' }
SycRunTestCommandStub >> chooseCaseFrom: testCases thenDo: aBlock [

	proposedCases := testCases
]

{ #category : 'initialization' }
SycRunTestCommandStub >> initialize [

	super initialize.
	notifiedResults := OrderedCollection new.
	proposedCases := OrderedCollection new
]

{ #category : 'accessing' }
SycRunTestCommandStub >> notifiedResults [

	^ notifiedResults
]

{ #category : 'execution' }
SycRunTestCommandStub >> notifyUserAboutResults: testResult with: message [

	notifiedResults add: testResult
]

{ #category : 'accessing' }
SycRunTestCommandStub >> proposedCases [

	^ proposedCases
]
