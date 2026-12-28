"
I test that a resource that cannot be set up makes the tests that need it fail, and only them.

The suites I run hold instances of my own class, each with the resources it needs:

	(TestSuiteFailingResourceTest new caseNeeding: { SimpleTestResourceFailing }) run
"
Class {
	#name : 'TestSuiteFailingResourceTest',
	#superclass : 'TestCase',
	#instVars : [
		'neededResources'
	],
	#category : 'SUnit-Tests-Core',
	#package : 'SUnit-Tests',
	#tag : 'Core'
}

{ #category : 'utilities' }
TestSuiteFailingResourceTest >> caseNeeding: aCollection [

	^ (self class selector: #succeed)
		  neededResources: aCollection;
		  yourself
]

{ #category : 'accessing' }
TestSuiteFailingResourceTest >> neededResources: aCollection [

	neededResources := aCollection
]

{ #category : 'running' }
TestSuiteFailingResourceTest >> resetResources [

	{
		SimpleTestResourceA.
		SimpleTestResourceA1.
		SimpleTestResourceA2 } do: [ :each | each reset ]
]

{ #category : 'accessing' }
TestSuiteFailingResourceTest >> resources [

	^ neededResources ifNil: [ super resources ]
]

{ #category : 'utilities' }
TestSuiteFailingResourceTest >> runSuiteWith: aTestCase [
	"Run aTestCase with a test that needs no resource and one that needs a resource that works. Check that these two pass, and answer the result."

	| others suite result |
	others := {
		          (self caseNeeding: #(  )).
		          (self caseNeeding: { SimpleTestResourceA1 }) }.
	suite := self classForTestSuite new.
	suite addTest: aTestCase.
	suite addTests: others.
	result := suite run.
	self assertCollection: result passed hasSameElements: others.
	self deny: SimpleTestResourceA1 isAlreadyAvailable.
	^ result
]

{ #category : 'running' }
TestSuiteFailingResourceTest >> setUp [
	"The suite that runs me may have set up the same resources for other tests."

	super setUp.
	self resetResources
]

{ #category : 'utilities' }
TestSuiteFailingResourceTest >> succeed [

	self assert: true
]

{ #category : 'running' }
TestSuiteFailingResourceTest >> tearDown [

	self resetResources.
	super tearDown
]

{ #category : 'tests' }
TestSuiteFailingResourceTest >> testDebugAfterAFailedRunSignalsTheErrorOfTheResource [

	self runSuiteWith: (self caseNeeding: { SimpleTestResourceFailing }).
	self
		should: [ (self caseNeeding: { SimpleTestResourceFailing }) debug ]
		raise: Error
		whoseDescriptionIncludes: 'No such server'
		description: 'The debugger opens on the error of the resource'
]

{ #category : 'tests' }
TestSuiteFailingResourceTest >> testResourceIsSetUpAgainAfterAFailure [

	SimpleTestResourceA2 preventAvailabilityDuring: [ self deny: SimpleTestResourceA2 isAvailable ].
	self assert: SimpleTestResourceA2 isAvailable
]

{ #category : 'tests' }
TestSuiteFailingResourceTest >> testResourceThatIsNotAvailable [

	| case result |
	case := self caseNeeding: { SimpleTestResourceA2 }.
	result := SimpleTestResourceA2 preventAvailabilityDuring: [ self runSuiteWith: case ].
	self assertCollection: result failures hasSameElements: { case }.
	self assertEmpty: result errors
]

{ #category : 'tests' }
TestSuiteFailingResourceTest >> testResourceThatNeedsABrokenResource [
	"SimpleTestResourceA needs SimpleTestResourceA1, which works, and then SimpleTestResourceA2. The one that works is torn down."

	| case suite result |
	case := self caseNeeding: { SimpleTestResourceA }.
	suite := self classForTestSuite new.
	suite addTest: case.
	result := SimpleTestResourceA2 preventAvailabilityDuring: [ suite run ].
	self assertCollection: result failures hasSameElements: { case }.
	self deny: SimpleTestResourceA1 isAlreadyAvailable
]

{ #category : 'tests' }
TestSuiteFailingResourceTest >> testResourceThatNoTestNeedsSignalsItsError [
	"Only the suite has the resource, so no test reports its failure: the run signals it."

	| suite |
	suite := self classForTestSuite new.
	suite addTest: (self caseNeeding: #(  )).
	suite resources: { SimpleTestResourceFailing }.
	self
		should: [ suite run ]
		raise: Error
		whoseDescriptionIncludes: 'No such server'
		description: 'The error of the resource comes out'.
	suite resources: { SimpleTestResourceA2 }.
	SimpleTestResourceA2 preventAvailabilityDuring: [ self should: [ suite run ] raise: self classForTestResult failure ]
]

{ #category : 'tests' }
TestSuiteFailingResourceTest >> testResourceThatSignalsAnError [

	| case result |
	case := self caseNeeding: { SimpleTestResourceFailing }.
	result := self runSuiteWith: case.
	self assertCollection: result errors hasSameElements: { case }.
	self assertEmpty: result failures
]
