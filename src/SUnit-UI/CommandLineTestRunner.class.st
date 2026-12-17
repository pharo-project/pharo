"
I am command line test runner. I run a TestSuite and outpout the progress in a terminal friendly way.
"
Class {
	#name : 'CommandLineTestRunner',
	#superclass : 'HDTestReport',
	#instVars : [
		'stderr',
		'stdout',
		'currentTest',
		'maxTest'
	],
	#category : 'SUnit-UI-Headless',
	#package : 'SUnit-UI',
	#tag : 'Headless'
}

{ #category : 'private' }
CommandLineTestRunner >> createStderr [
	^ Stdio stderr
]

{ #category : 'private' }
CommandLineTestRunner >> createStdout [
	^ Stdio stdout
]

{ #category : 'running' }
CommandLineTestRunner >> done [
]

{ #category : 'helpers' }
CommandLineTestRunner >> increaseTestCount [
	currentTest := currentTest + 1
]

{ #category : 'helpers' }
CommandLineTestRunner >> print: longErrorMessage short: shortErrorMessage of: aTestCase [
	| cr |

	cr := OSPlatform current lineEnding.
	self stdout
		<< (shortErrorMessage trimBoth padRightTo: 10)
		<< aTestCase printString
		<< cr.
	longErrorMessage isEmptyOrNil
		ifFalse: [ self stdout << longErrorMessage << cr ]
]

{ #category : 'printing' }
CommandLineTestRunner >> printReport [
	| cr |
	cr := OSPlatform current lineEnding.

	self stderr
		<< cr
		<< 'Finished running ' << maxTest asString
		<< ' Test' << (maxTest = 1 ifTrue: [''] ifFalse: ['s'])
		<< cr
]

{ #category : 'printing' }
CommandLineTestRunner >> printTestCase: aTestCase [
]

{ #category : 'running' }
CommandLineTestRunner >> recordPassOf: aTestCase [
	self
		print: nil
		short: ' [OK]'
		of: aTestCase
]

{ #category : 'running' }
CommandLineTestRunner >> recordSkip: aTestSkip duringTest: aTestCase [
	self
		print: nil
		short: ' [SKIPPED]'
		of: aTestCase
]

{ #category : 'running' }
CommandLineTestRunner >> reportTestCase: aTestCase runBlock: aBlock [

	self increaseTestCount.
	self printTestCase: aTestCase.
	aBlock value
]

{ #category : 'running' }
CommandLineTestRunner >> setUp [

	currentTest := 0.
	maxTest := suite tests size
]

{ #category : 'helpers' }
CommandLineTestRunner >> stackTraceFor: anError [

	^ anError stackTraceString copyReplaceAll: String cr with: OSPlatform current lineEnding
]

{ #category : 'accessing' }
CommandLineTestRunner >> stderr [
	(stderr isNil or: [ stderr closed ])
		ifTrue: [ stderr := self createStderr ].
	^ stderr
]

{ #category : 'accessing' }
CommandLineTestRunner >> stdout [
	(stdout isNil or: [ stdout closed ])
		ifTrue: [ stdout := self createStdout ].

	^ stdout
]

{ #category : 'running' }
CommandLineTestRunner >> tearDown [
	self printReport
]

{ #category : 'private' }
CommandLineTestRunner >> writeError: anError of: aTestCase [
	self
		print: (self stackTraceFor: anError)
		short: ' [ERROR]'
		of: aTestCase
]

{ #category : 'private' }
CommandLineTestRunner >> writeFailure: anError of: aTestCase [
	self
		print: (self stackTraceFor: anError)
		short: ' [FAIL]'
		of: aTestCase
]
