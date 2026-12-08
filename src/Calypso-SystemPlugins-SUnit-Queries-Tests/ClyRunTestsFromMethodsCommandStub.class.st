"
I keep the test results I am asked to show instead of showing them, so that tests can check them.
"
Class {
	#name : 'ClyRunTestsFromMethodsCommandStub',
	#superclass : 'ClyRunTestsFromMethodsCommand',
	#instVars : [
		'notifiedResults'
	],
	#category : 'Calypso-SystemPlugins-SUnit-Queries-Tests',
	#package : 'Calypso-SystemPlugins-SUnit-Queries-Tests'
}

{ #category : 'execution' }
ClyRunTestsFromMethodsCommandStub >> chooseCaseFrom: testCases thenDo: aBlock [
	"Choose the first one instead of opening a dialog"

	aBlock value: testCases first
]

{ #category : 'accessing' }
ClyRunTestsFromMethodsCommandStub >> notifiedResults [

	^ notifiedResults ifNil: [ notifiedResults := OrderedCollection new ]
]

{ #category : 'execution' }
ClyRunTestsFromMethodsCommandStub >> notifyUserAboutResults: testResult with: message [

	self notifiedResults add: testResult
]
