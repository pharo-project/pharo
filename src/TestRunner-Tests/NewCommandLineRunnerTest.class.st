Class {
	#name : 'NewCommandLineRunnerTest',
	#superclass : 'NewTestRunnerTest',
	#category : 'TestRunner-Tests-Core',
	#package : 'TestRunner-Tests',
	#tag : 'Core'
}

{ #category : 'testing' }
NewCommandLineRunnerTest class >> shouldInheritSelectors [
	^ true
]

{ #category : 'running' }
NewCommandLineRunnerTest >> setUp [

	super setUp.
	runner := NewCommandLineRunner new
]

{ #category : 'tests' }
NewCommandLineRunnerTest >> testReporterDatasShouldBeResetBeetwenTwoExecution [
	"The XmlReporter writes GreenTest.xml in the working directory: delete it, so that the test leaves no file behind"

	runner reporter: XmlReporter new.
	[
		runner run: GreenTest.
		self assert: runner reporter datasAreReseted ]
		ensure: [ (FileSystem workingDirectory / 'GreenTest.xml') ensureDelete ]
]
