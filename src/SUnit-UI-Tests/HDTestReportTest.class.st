"
I test HDTestReport, which runs the tests of the test command when it writes JUnit XML.

The suites I run hold instances of my own class, each with the resources it needs:

	(HDTestReportTest selector: #succeed) neededResources: { AResource }
"
Class {
	#name : 'HDTestReportTest',
	#superclass : 'TestCase',
	#instVars : [
		'neededResources'
	],
	#category : 'SUnit-UI-Tests-Commands',
	#package : 'SUnit-UI-Tests',
	#tag : 'Commands'
}

{ #category : 'accessing' }
HDTestReportTest >> neededResources: aCollection [

	neededResources := aCollection
]

{ #category : 'accessing' }
HDTestReportTest >> resources [

	^ neededResources ifNil: [ super resources ]
]

{ #category : 'utilities' }
HDTestReportTest >> succeed [

	self assert: true
]

{ #category : 'tests' }
HDTestReportTest >> testResourceThatSignalsAnError [
	"The test that needs the resource is an error, the other one passes."

	| resource suite report |
	resource := TestResource newAnonymousSubclass.
	resource compile: 'setUp self error: ''No such server'''.
	suite := TestSuite named: (self temporaryDirectory / 'suite') fullName.
	suite
		addTest: (self class selector: #succeed);
		addTest: ((self class selector: #succeed)
			 neededResources: { resource };
			 yourself).
	report := HDTestReport new
		          stageName: '';
		          progressFileName: (self temporaryDirectory / 'progress.log') fullName;
		          shouldSerializeError: false;
		          yourself.
	report runSuite: suite.
	self assert: report suitePassing equals: 1.
	self assert: report suiteErrors equals: 1.
	self assert: ((self temporaryDirectory / 'suite-Test.xml') contents includesSubstring: 'No such server')
]
