"
Runs all selected test methods using selected test cases (runTestCases)

I run all selected test methods using selected test cases (runTestCases) as their implementation.
I am allow browser to run inherited test method by selected class.
 
Internal Representation and Key Implementation Points.

    Instance Variables
	runTestCases:		<Collection of<TestCase class>>
"
Class {
	#name : 'ClyRunTestsFromMethodsCommand',
	#superclass : 'ClyRunTestsFromSelectedItemsCommand',
	#instVars : [
		'runTestCases'
	],
	#category : 'Calypso-SystemPlugins-SUnit-Browser-Commands',
	#package : 'Calypso-SystemPlugins-SUnit-Browser',
	#tag : 'Commands'
}

{ #category : 'execution' }
ClyRunTestsFromMethodsCommand >> executeRefactoring [
	self testItems do: [:each | self runTestItem: each ]
]

{ #category : 'accessing' }
ClyRunTestsFromMethodsCommand >> iconName [

	| fullResult |
	fullResult := self testResult.
	self runTestCases do: [ :each |
		fullResult concreteResultOf: self runTestCases first ifPresent: [:testResult |
			^testResult iconName ]].

	^fullResult iconName
]

{ #category : 'execution' }
ClyRunTestsFromMethodsCommand >> runTest: testSelector of: testClass [

	| testResult |
	testResult := testClass classForTestResult new.
	[ (testClass suiteForSelector: testSelector) tests do: [ :each | each debug: testResult ] ]
		ensure: [ testResult updateResultsInHistory ].

	self
		notifyUserAboutResults: testResult
		with: 'Method: ' , testClass asString , '>>#' , testSelector asString
]

{ #category : 'accessing' }
ClyRunTestsFromMethodsCommand >> runTestCases [
	^ runTestCases ifNil: [ self context ifNotNil: [ :ctx | ctx selectedClasses ] ]
]

{ #category : 'execution' }
ClyRunTestsFromMethodsCommand >> runTestItem: testItem [

	| testSelector |
	testSelector := self testSelectorOf: testItem.

	(self targetTestCasesFor: testItem) do: [ :each |
		self runTest: testSelector of: each ]
]

{ #category : 'execution' }
ClyRunTestsFromMethodsCommand >> targetTestCasesFor: testItem [
	| fullResult itemTestCases |
	itemTestCases := IdentitySet new.
	fullResult := self testResultOf: testItem.

	self runTestCases do: [:each |
		fullResult concreteResultOf: each ifPresent: [ :concreteResult |
			itemTestCases add: each ]].

	^itemTestCases ifEmpty: [fullResult testCases ]
]

{ #category : 'execution' }
ClyRunTestsFromMethodsCommand >> testSelectorOf: testMethodItem [

	^testMethodItem name asSymbol
]
