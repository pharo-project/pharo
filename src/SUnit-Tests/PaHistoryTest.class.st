"
I test what the history remembers about the methods of a parametrized test, with PaHistoryMockTest, which has three cases.

Some of my tests run the method `numberIsOdd`, which fails for its second case. The others run nothing: they write the status of the cases by hand (`recordCase:as:`), for a method that does not exist (`#someTest`).
"
Class {
	#name : 'PaHistoryTest',
	#superclass : 'TestCase',
	#category : 'SUnit-Tests-Parametrized',
	#package : 'SUnit-Tests',
	#tag : 'Parametrized'
}

{ #category : 'helpers' }
PaHistoryTest >> recordCase: anIndex as: aSymbol [
	"Write the status of one case of #someTest in the history, without running it"

	PaHistoryMockTest recordStatus: aSymbol of: ((PaHistoryMockTest suiteForSelector: #someTest) tests at: anIndex)
]

{ #category : 'running' }
PaHistoryTest >> tearDown [

	PaHistoryMockTest resetHistory.
	super tearDown
]

{ #category : 'tests' }
PaHistoryTest >> testCasesThatDidNotRun [

	self recordCase: 2 as: #passed.
	self assert: (PaHistoryMockTest caseStatusesOf: #someTest) equals: #( #notRun #passed #notRun )
]

{ #category : 'tests' }
PaHistoryTest >> testDebugRunsEveryCase [

	self assert: (PaHistoryMockTest debug: #testNumberIsSet) passedCount equals: 3.
	self assert: (PaHistoryMockTest caseStatusesOf: #testNumberIsSet) equals: #( #passed #passed #passed )
]

{ #category : 'tests' }
PaHistoryTest >> testErrorIsWorseThanFailure [

	self recordCase: 1 as: #errors.
	self recordCase: 2 as: #failures.
	self assert: (PaHistoryMockTest methodRaisedError: #someTest).
	self deny: (PaHistoryMockTest methodFailed: #someTest)
]

{ #category : 'tests' }
PaHistoryTest >> testMethodFailsIfOneCaseFailed [

	self recordCase: 1 as: #passed.
	self recordCase: 2 as: #failures.
	self recordCase: 3 as: #passed.
	self assert: (PaHistoryMockTest methodFailed: #someTest).
	self deny: (PaHistoryMockTest methodPassed: #someTest)
]

{ #category : 'tests' }
PaHistoryTest >> testMethodPassesOnceTheFailedCasePasses [

	self recordCase: 1 as: #passed.
	self recordCase: 2 as: #failures.
	self recordCase: 2 as: #passed.
	self assert: (PaHistoryMockTest methodPassed: #someTest).
	self deny: (PaHistoryMockTest methodFailed: #someTest)
]

{ #category : 'tests' }
PaHistoryTest >> testRemovingACaseForgetsTheOldStatuses [
	"The matrix had three cases and now has two: the failure of the third one must not stay"

	| firstCaseOfTwo |
	self recordCase: 3 as: #failures.

	firstCaseOfTwo := PaHistoryMockTest selector: #someTest.
	firstCaseOfTwo parametersToUse: { #number -> 1 } caseIndex: 1 of: 2.
	PaHistoryMockTest recordStatus: #passed of: firstCaseOfTwo.

	self assert: (PaHistoryMockTest caseStatusesOf: #someTest) equals: #( #passed #notRun ).
	self assert: (PaHistoryMockTest methodPassed: #someTest)
]

{ #category : 'tests' }
PaHistoryTest >> testRemovingAMethodFromTheHistoryForgetsItsCases [

	self recordCase: 2 as: #failures.
	PaHistoryMockTest forgetStatusOf: #someTest.
	self assertEmpty: (PaHistoryMockTest caseStatusesOf: #someTest).
	self deny: (PaHistoryMockTest methodFailed: #someTest)
]

{ #category : 'tests' }
PaHistoryTest >> testResettingTheHistoryForgetsTheCases [

	self recordCase: 2 as: #failures.
	PaHistoryMockTest resetHistory.
	self assertEmpty: (PaHistoryMockTest caseStatusesOf: #someTest)
]

{ #category : 'tests' }
PaHistoryTest >> testRunRunsEveryCase [

	| result |
	result := PaHistoryMockTest run: #numberIsOdd.
	self assert: result passedCount equals: 2.
	self assert: result failureCount equals: 1
]

{ #category : 'tests' }
PaHistoryTest >> testRunningASuite [

	(PaHistoryMockTest suiteForSelector: #numberIsOdd) run.
	self assert: (PaHistoryMockTest caseStatusesOf: #numberIsOdd) equals: #( #passed #failures #passed ).
	self assert: (PaHistoryMockTest methodFailed: #numberIsOdd).
	self deny: (PaHistoryMockTest methodPassed: #numberIsOdd)
]

{ #category : 'tests' }
PaHistoryTest >> testRunningASuiteForgetsTheOtherMethods [

	self recordCase: 1 as: #passed.
	(PaHistoryMockTest suiteForSelector: #numberIsOdd) run.
	self assertEmpty: (PaHistoryMockTest caseStatusesOf: #someTest).
	self denyEmpty: (PaHistoryMockTest caseStatusesOf: #numberIsOdd).
	self deny: (PaHistoryMockTest methodPassed: #someTest)
]

{ #category : 'tests' }
PaHistoryTest >> testRunningTheWholeClass [

	PaHistoryMockTest suite run.
	self assert: (PaHistoryMockTest caseStatusesOf: #testNumberIsSet) equals: #( #passed #passed #passed )
]

{ #category : 'tests' }
PaHistoryTest >> testTestWithoutParametersHasNoCases [
	"PaSuiteTest is a parametrized test class that does not define testParameters, so its matrix is empty. Its tests run once, without parameters, as normal tests."

	| testWithoutParameters |
	testWithoutParameters := (PaSuiteTest suiteForSelector: #someTest) tests first.
	[
	PaSuiteTest recordStatus: #passed of: testWithoutParameters.
	self assert: (PaSuiteTest methodPassed: #someTest).
	self assertEmpty: (PaSuiteTest caseStatusesOf: #someTest) ] ensure: [ PaSuiteTest forgetStatusOf: #someTest ]
]
