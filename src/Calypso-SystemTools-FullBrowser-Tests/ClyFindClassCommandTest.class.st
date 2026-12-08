"
I test which classes ClyFindClassCommand lets the user choose from.
"
Class {
	#name : 'ClyFindClassCommandTest',
	#superclass : 'TestCase',
	#instVars : [
		'environment',
		'browser'
	],
	#category : 'Calypso-SystemTools-FullBrowser-Tests',
	#package : 'Calypso-SystemTools-FullBrowser-Tests'
}

{ #category : 'running' }
ClyFindClassCommandTest >> classesToChooseFrom [

	^ browser itemsForQuery: self command classQuery
]

{ #category : 'running' }
ClyFindClassCommandTest >> command [

	^ ClyFindClassCommand new
		  context: browser createCommandContext;
		  yourself
]

{ #category : 'running' }
ClyFindClassCommandTest >> setUp [

	super setUp.

	environment := ClyNavigationEnvironment overSystemEnvironment: ClySystemEnvironment currentImage.
	environment detachFromSystem.

	browser := ClyFullBrowserMorph new.
	browser navigationEnvironment: environment.
	browser plugins removeAll.
	browser prepareInitialState
]

{ #category : 'tests' }
ClyFindClassCommandTest >> testListsAllClassesWithoutSelectedPackage [

	self assert: self command classQuery equals: ClyAllClassesQuery sorted
]

{ #category : 'tests' }
ClyFindClassCommandTest >> testListsOnlyClassesOfSelectedPackage [

	| package |
	package := ClyClass1FromP1Mock package.
	browser selectPackage: package.

	self
		assert: self classesToChooseFrom asSet
		equals: (package definedClasses , (package extendedClasses collect: [ :each | each instanceSide ])) asSet
]
