"
I test that a suite made of other suites sets up a resource that they share only once, and resets it at the end.

Each test of the suites that I run remembers in `seen` the instance of the resource that it gets. A resource that is set up again has another instance.

	TestSuiteNestedResourceTest buildSuite run
"
Class {
	#name : 'TestSuiteNestedResourceTest',
	#superclass : 'TestCase',
	#instVars : [
		'seen'
	],
	#category : 'SUnit-Tests-Core',
	#package : 'SUnit-Tests',
	#tag : 'Core'
}

{ #category : 'utilities' }
TestSuiteNestedResourceTest >> assertSeenOnceSetUp: anInteger [
	"Check that anInteger tests saw the same instance of a resource, and that it is torn down."

	self assert: seen size equals: anInteger.
	self assert: seen asIdentitySet size equals: 1.
	self assert: seen first runningState equals: seen first stoppedStateSymbol
]

{ #category : 'utilities' }
TestSuiteNestedResourceTest >> caseSeeing: aResource [

	^ SimpleBlockTestCase needing: { aResource } do: [ seen add: aResource current ]
]

{ #category : 'running' }
TestSuiteNestedResourceTest >> resetResources [

	{
		SimpleTestResourceA.
		SimpleTestResourceA1.
		SimpleTestResourceA2 } do: [ :each | each reset ]
]

{ #category : 'running' }
TestSuiteNestedResourceTest >> setUp [
	"The suite that runs me may have set up the same resources for other tests."

	super setUp.
	seen := OrderedCollection new.
	self resetResources
]

{ #category : 'utilities' }
TestSuiteNestedResourceTest >> suiteOf: aCollection [

	^ self classForTestSuite new
		  addTests: aCollection;
		  yourself
]

{ #category : 'utilities' }
TestSuiteNestedResourceTest >> suiteWithABrokenResource [
	"SimpleTestResourceA needs SimpleTestResourceA1, which works, and SimpleTestResourceA2, which the tests prevent."

	^ self suiteOf: ((1 to: 2) collect: [ :each | self suiteOf: { (SimpleBlockTestCase needing: { SimpleTestResourceA } do: [ ]) } ])
]

{ #category : 'running' }
TestSuiteNestedResourceTest >> tearDown [

	self resetResources.
	super tearDown
]

{ #category : 'tests' }
TestSuiteNestedResourceTest >> testDebugResetsAResourceThatABrokenOneNeeds [

	SimpleTestResourceA2 preventAvailabilityDuring: [
		self should: [ self suiteWithABrokenResource debug ] raise: self classForTestResult failure ].
	self deny: SimpleTestResourceA1 isAlreadyAvailable
]

{ #category : 'tests' }
TestSuiteNestedResourceTest >> testDebugSetsUpASharedResourceOnce [

	| inner |
	inner := self suiteOf: {
		         (self caseSeeing: SimpleTestResourceA1).
		         (self caseSeeing: SimpleTestResourceA1) }.
	(self suiteOf: {
		 inner.
		 (self suiteOf: { (self caseSeeing: SimpleTestResourceA1) }) }) debug.
	self assertSeenOnceSetUp: 3
]

{ #category : 'tests' }
TestSuiteNestedResourceTest >> testInnerSuiteRunAloneResetsItsResource [

	| inner |
	inner := self suiteOf: { (self caseSeeing: SimpleTestResourceA1) }.
	(self suiteOf: { inner }) run.
	seen removeAll.
	inner run.
	self assertSeenOnceSetUp: 1
]

{ #category : 'tests' }
TestSuiteNestedResourceTest >> testResourceThatOnlyInnerSuitesHaveIsResetByEach [
	"SimpleTestResourceA needs SimpleTestResourceA1. The inner suites reset the first, and leave the second to the outer suite."

	| onlyInner outer |
	onlyInner := OrderedCollection new.
	outer := self suiteOf: ((1 to: 2) collect: [ :each |
		          (self suiteOf: { (SimpleBlockTestCase needing: #(  ) do: [
			            onlyInner add: SimpleTestResourceA rawCurrentForTest.
			            seen add: SimpleTestResourceA1 rawCurrentForTest ]) })
			          resources: { SimpleTestResourceA };
			          yourself ]).
	outer resources: { SimpleTestResourceA1 }.
	outer run.
	self assertSeenOnceSetUp: 2.
	self assert: onlyInner asIdentitySet size equals: 2.
	onlyInner do: [ :each | self assert: each runningState equals: each stoppedStateSymbol ]
]

{ #category : 'tests' }
TestSuiteNestedResourceTest >> testRunResetsAResourceThatABrokenOneNeeds [

	| result |
	result := SimpleTestResourceA2 preventAvailabilityDuring: [ self suiteWithABrokenResource run ].
	self assert: result failureCount equals: 2.
	self deny: SimpleTestResourceA1 isAlreadyAvailable
]

{ #category : 'tests' }
TestSuiteNestedResourceTest >> testRunSetsUpASharedResourceOnce [

	| inner |
	inner := self suiteOf: { (self caseSeeing: SimpleTestResourceA1) }.
	(self suiteOf: {
		 (self suiteOf: {
			  inner.
			  (self suiteOf: { (self caseSeeing: SimpleTestResourceA1) }) }).
		 (self suiteOf: { (self caseSeeing: SimpleTestResourceA1) }) }) run.
	self assertSeenOnceSetUp: 3
]

{ #category : 'tests' }
TestSuiteNestedResourceTest >> testSharedResourceIsResetWhenATestFails [

	| failing result |
	failing := SimpleBlockTestCase needing: { SimpleTestResourceA1 } do: [
		           seen add: SimpleTestResourceA1 current.
		           self fail ].
	result := (self suiteOf: {
		           (self suiteOf: { failing }).
		           (self suiteOf: { (self caseSeeing: SimpleTestResourceA1) }) }) run.
	self assertCollection: result failures hasSameElements: { failing }.
	self assertSeenOnceSetUp: 2
]

{ #category : 'tests' }
TestSuiteNestedResourceTest >> testSharedResourceIsResetWhenTheRunIsStopped [

	| stopping ended |
	stopping := SimpleBlockTestCase needing: { SimpleTestResourceA1 } do: [
		            seen add: SimpleTestResourceA1 current.
		            Processor activeProcess terminate ].
	ended := Semaphore new.
	[ [ (self suiteOf: { (self suiteOf: { stopping }) }) run ] ensure: [ ended signal ] ] fork.
	self deny: (ended waitTimeoutSeconds: 5).
	self assertSeenOnceSetUp: 1
]
