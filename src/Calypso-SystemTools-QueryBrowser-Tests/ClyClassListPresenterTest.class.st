Class {
	#name : 'ClyClassListPresenterTest',
	#superclass : 'TestCase',
	#instVars : [
		'window'
	],
	#category : 'Calypso-SystemTools-QueryBrowser-Tests-Tests',
	#package : 'Calypso-SystemTools-QueryBrowser-Tests',
	#tag : 'Tests'
}

{ #category : 'running' }
ClyClassListPresenterTest >> tearDown [

	window ifNotNil: [ window close ].
	super tearDown
]

{ #category : 'tests' }
ClyClassListPresenterTest >> testBrowseClassesOpensAWindowWithTheTitle [

	window := ClyClassListPresenter browseClasses: { Set } title: 'Some classes'.

	self assert: window isOpen.
	self assert: window title equals: 'Some classes'
]

{ #category : 'tests' }
ClyClassListPresenterTest >> testBrowseClassesWithoutClassesInforms [

	self should: [ ClyClassListPresenter browseClasses: #(  ) title: 'Some classes' ] raise: InformativeNotification
]

{ #category : 'tests' }
ClyClassListPresenterTest >> testIsRegisteredAsClassList [

	self assert: (Smalltalk tools toolNamed: #classList) equals: ClyClassListPresenter
]

{ #category : 'tests' }
ClyClassListPresenterTest >> testOpensTheActivatedClassInTheBrowser [

	| browser tools presenter |
	browser := MockObject new.
	browser on: #openOnClass: with: Set.
	tools := ToolRegistry new.
	tools register: browser as: #browser.
	presenter := ClyClassListPresenter newApplication: (ClyPharoApplicationStub new tools: tools).
	presenter classes: { Array. Set }.

	presenter classesTable doActivateAtIndex: 2.

	self verify: browser
]

{ #category : 'tests' }
ClyClassListPresenterTest >> testShowsTheClassesSortedByName [

	| presenter |
	presenter := ClyClassListPresenter new.

	presenter classes: { Set. Array }.

	self assert: presenter classesTable items asArray equals: { Array. Set }
]
