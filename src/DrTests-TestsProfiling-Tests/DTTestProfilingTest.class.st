Class {
	#name : 'DTTestProfilingTest',
	#superclass : 'TestCase',
	#instVars : [
		'package',
		'classes',
		'dTconf',
		'plugin'
	],
	#category : 'DrTests-TestsProfiling-Tests',
	#package : 'DrTests-TestsProfiling-Tests'
}

{ #category : 'running' }
DTTestProfilingTest >> setUp [

	super setUp.
	plugin := DTTestsProfilingPlugin new.
	package := self packageOrganizer packageNamed: 'DrTests-TestCoverage-Tests-Mocks'.
	classes := plugin itemsToBeAnalysedFor: { package }.
	dTconf := DTPluginConfiguration items: classes packages: { package }
]

{ #category : 'tests' }
DTTestProfilingTest >> testCoverageResultIsAnInstanceOfDTTestProfilingResult [
	| result |
	result := plugin runForConfiguration: dTconf.
	self assert: result class equals: DTTestsProfilingResult
]

{ #category : 'tests' }
DTTestProfilingTest >> testDTTestCoverageResulLeafsContentHaveATestCase [
	| resultTree leafs |
	resultTree := (plugin runForConfiguration: dTconf) buildTreeForUI.
	leafs := resultTree subResults at: 4.
	self
		assert:
			(leafs subResults
				allSatisfy: [ :subResult | subResult content testCase isKindOf: TestCase])
]

{ #category : 'tests' }
DTTestProfilingTest >> testDTTestCoverageResulLeafsContentHaveATestResult [
	| resultTree leafs |
	resultTree := (plugin runForConfiguration: dTconf) buildTreeForUI.
	leafs := resultTree subResults at: 4.
	self
		assert:
			(leafs subResults
				allSatisfy: [ :subResult | subResult content testResult isKindOf: TestResult ])
]

{ #category : 'tests' }
DTTestProfilingTest >> testDTTestCoverageResulLeafsContentHaveDuration [
	| resultTree leafs |
	resultTree := (plugin runForConfiguration: dTconf) buildTreeForUI.
	leafs := resultTree subResults at: 4.
	self
		assert:
			(leafs subResults
				allSatisfy: [ :subResult | subResult content duration class = Duration ])
]

{ #category : 'tests' }
DTTestProfilingTest >> testDTTestCoverageResultHas4Nodes [
	| resultTree |
	resultTree := (plugin runForConfiguration: dTconf) buildTreeForUI.
	self assert: resultTree subResults size equals: 4
]

{ #category : 'tests' }
DTTestProfilingTest >> testDTTestCoverageResultTheSecondNodeSubResultsAreLeafs [
	| resultTree leafs |
	resultTree := (plugin runForConfiguration: dTconf) buildTreeForUI.
	leafs := resultTree subResults at: 3.
	self
		assert:
			(leafs subResults
				allSatisfy: [ :subResult | subResult class = DTTreeLeafNode  ])
]

{ #category : 'tests' }
DTTestProfilingTest >> testDTTestCoverageResultTheThirdNodeSubResultsLeafsContentsAreDTTestCaseProfilingData [
	| resultTree leafs |
	resultTree := (plugin runForConfiguration: dTconf) buildTreeForUI.
	leafs := resultTree subResults at: 3.
	self
		assert:
			(leafs subResults
				allSatisfy: [ :subResult | subResult content class = DTTestCaseProfilingData  ])
]

{ #category : 'tests' }
DTTestProfilingTest >> testItemsAvailableInTestProfilerPlugin [
	| items |
	items := plugin itemsToBeAnalysedFor: {package}.
	self
		assert:
			(items
				allSatisfy: [ :p | p methods anySatisfy: [ :m | m isTestMethod ] ])
]
