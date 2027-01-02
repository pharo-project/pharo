Class {
	#name : 'DTTestCoverageTest',
	#superclass : 'TestCase',
	#instVars : [
		'plugin',
		'package',
		'pluginConfiguration'
	],
	#category : 'DrTests-TestCoverage-Tests',
	#package : 'DrTests-TestCoverage-Tests'
}

{ #category : 'running' }
DTTestCoverageTest >> setUp [

	super setUp.
	package := self packageOrganizer packageNamed: 'DrTests-TestCoverage-Tests-Mocks'.
	"The test classes are in the same package as classes under test."
	pluginConfiguration := DTPluginConfiguration items: { package } packages: { package }.
	plugin := DTTestCoveragePlugin new
]

{ #category : 'tests' }
DTTestCoverageTest >> testCoveragePercentForMock [

	| result |
	result := plugin runForConfiguration: pluginConfiguration.
	self assert: result percent class equals: ScaledDecimal
]

{ #category : 'tests' }
DTTestCoverageTest >> testCoverageResultIsAnInstanceOfDTTestCoverageResult [

	| result |
	result := plugin runForConfiguration: pluginConfiguration.
	self assert: result class equals: DTTestCoverageResult
]

{ #category : 'tests' }
DTTestCoverageTest >> testDTTestCoverageResultAsResultForDrTests [
	"the packages contains at least one test class"

	| items |
	items := plugin packagesAvailableForAnalysis.
	self
		assert:
			(items
				allSatisfy: [ :p | p definedClasses anySatisfy: [ :c | c isTestCase ] ])
]

{ #category : 'tests' }
DTTestCoverageTest >> testDTTestCoverageResultBuildTreeForUIContainsNodes [

	| resultTree |
	resultTree := (plugin runForConfiguration: pluginConfiguration) buildTreeForUI.
	self
		assert:
			(resultTree subResults
				allSatisfy: [ :subResult | subResult class = DTTreeNode ])
]

{ #category : 'tests' }
DTTestCoverageTest >> testDTTestCoverageResultHas2Nodes [

	| resultTree |
	resultTree := (plugin runForConfiguration: pluginConfiguration) buildTreeForUI.
	self assert: resultTree subResults size equals: 3
]

{ #category : 'improvements' }
DTTestCoverageTest >> testDTTestCoverageResultHasCovered_Uncovered_PartiallyCoveredMethods [

	| result |
	result := plugin runForConfiguration: pluginConfiguration.
	self assert: result methodList size equals: 1.
	self assert: result partiallyCoveredMethods size equals: 1 .
]

{ #category : 'tests' }
DTTestCoverageTest >> testDTTestCoverageResultTheFirstNodeIsPercent [

	| resultTree |
	resultTree := (plugin runForConfiguration: pluginConfiguration) buildTreeForUI.
	self
		assert:
			((resultTree subResults at: 1) name
				includesSubstring: '% Code Coverage')
]

{ #category : 'tests' }
DTTestCoverageTest >> testDTTestCoverageResultTheSecondNodeSubResultsAreLeafs [

	| resultTree leafs |
	resultTree := (plugin runForConfiguration: pluginConfiguration) buildTreeForUI.
	leafs := resultTree subResults at: 2.
	self
		assert: (leafs subResults allSatisfy: #isLeaf )
]

{ #category : 'tests' }
DTTestCoverageTest >> testItemsAvailableInTestCoveragePlugin [
	| items |
	items := plugin itemsToBeAnalysedFor: package.
	self
		assert:
			(items
				allSatisfy: [ :p | p definedClasses anySatisfy: [ :c | c isTestCase not ] ])
]

{ #category : 'tests' }
DTTestCoverageTest >> testNotExecutedMethodList [

	| result notExecutedMethodList |
	result := plugin runForConfiguration: pluginConfiguration.
	notExecutedMethodList := {(MockForCoverage >> #method2ForMock:)}.
	self
		assert:
			(notExecutedMethodList
				allSatisfy: [ :expectedNotExecutedMethod |
					result methodList
						anySatisfy: [ :anyMethod |
							anyMethod methodClass = expectedNotExecutedMethod methodClass
								and: [ anyMethod selector = expectedNotExecutedMethod selector ] ] ])
]

{ #category : 'tests' }
DTTestCoverageTest >> testPackagesAvailableInTestCoveragePlugin [
	| items |
	items := plugin packagesAvailableForAnalysis.
	self
		assert:
			(items
				allSatisfy: [ :p | p definedClasses anySatisfy: [ :c | c isTestCase ] ])
]

{ #category : 'tests' }
DTTestCoverageTest >> testRunSuiteUnsubscribesPluginFromTestSuiteAnnouncer [

	| suite |
	suite := TestSuite new.
	plugin runSuite: suite withResult: TestResult new.
	self assert: suite testSuiteAnnouncer numberOfSubscriptions equals: 0
]
