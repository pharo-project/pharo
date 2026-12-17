"
I keep what I am asked to show instead of showing it, so that tests can check it: the test results, and the failing cases that the dialog proposes.

A test plays the user who chooses a case in the dialog with `chooseCase:`.
"
Class {
	#name : 'ClyRunTestsFromMethodsCommandStub',
	#superclass : 'ClyRunTestsFromMethodsCommand',
	#instVars : [
		'notifiedResults',
		'proposedCases',
		'debugAction'
	],
	#category : 'Calypso-SystemPlugins-SUnit-Queries-Tests',
	#package : 'Calypso-SystemPlugins-SUnit-Queries-Tests'
}

{ #category : 'execution' }
ClyRunTestsFromMethodsCommandStub >> chooseCase: aTestCase [
	"Do what the dialog does when the user accepts it"

	debugAction value: aTestCase
]

{ #category : 'execution' }
ClyRunTestsFromMethodsCommandStub >> chooseCaseFrom: testCases thenDo: aBlock [
	"Do not open the dialog: a test chooses the case with chooseCase:"

	proposedCases := testCases.
	debugAction := aBlock
]

{ #category : 'initialization' }
ClyRunTestsFromMethodsCommandStub >> initialize [

	super initialize.
	notifiedResults := OrderedCollection new.
	proposedCases := OrderedCollection new
]

{ #category : 'accessing' }
ClyRunTestsFromMethodsCommandStub >> notifiedResults [

	^ notifiedResults
]

{ #category : 'execution' }
ClyRunTestsFromMethodsCommandStub >> notifyUserAboutResults: testResult with: message [

	self notifiedResults add: testResult
]

{ #category : 'accessing' }
ClyRunTestsFromMethodsCommandStub >> proposedCases [

	^ proposedCases
]
