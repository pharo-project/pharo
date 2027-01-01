"
I type in the package filter of a full browser, in a world of my own, and check that the package view shows only the matching packages.
"
Class {
	#name : 'ClyPackageFilterTest',
	#superclass : 'TestCase',
	#instVars : [
		'world',
		'hand',
		'browser',
		'savedDefaultFilter'
	],
	#category : 'Calypso-SystemTools-FullBrowser-Tests',
	#package : 'Calypso-SystemTools-FullBrowser-Tests'
}

{ #category : 'helpers' }
ClyPackageFilterTest >> assertPackageRowsAfterAPauseSatisfy: aBlock [

	self runAlarmsAfterAPause.
	self assert: (aBlock value: self packageRows) description: 'Package rows not filtered: ' , self packageRows printString
]

{ #category : 'helpers' }
ClyPackageFilterTest >> clickAt: aPoint [

	#( #mouseDown #mouseUp ) do: [ :type |
		hand handleEvent: (MouseButtonEvent new
			 setType: type
			 position: aPoint
			 which: MouseButtonEvent redButton
			 buttons: (type = #mouseDown
				  ifTrue: [ MouseButtonEvent redButton ]
				  ifFalse: [ 0 ])
			 hand: hand
			 stamp: 0) ]
]

{ #category : 'helpers' }
ClyPackageFilterTest >> packageRows [

	^ browser packageView table dataSource numberOfRows
]

{ #category : 'helpers' }
ClyPackageFilterTest >> runAlarmsAfterAPause [
	"Run the alarms of the browser's world as its UI loop does once the user stops typing"

	browser world worldState triggerAlarmsBefore: Time millisecondClockValue + 1000
]

{ #category : 'running' }
ClyPackageFilterTest >> setUp [

	| environment |
	super setUp.
	savedDefaultFilter := (ClyFullBrowserMorph classVariableNamed: #DefaultPackageFilter) value.
	(ClyFullBrowserMorph classVariableNamed: #DefaultPackageFilter) value: nil.
	world := WorldMorph new.
	self startAlarmsOf: world.
	hand := HandMorph new.
	world addHand: hand.
	world activeHand: hand.
	environment := ClyNavigationEnvironment overSystemEnvironment: ClySystemEnvironment currentImage.
	environment detachFromSystem.
	browser := ClyFullBrowserMorph new.
	browser navigationEnvironment: environment.
	browser plugins removeAll.
	browser prepareInitialState.
	browser extent: 800 @ 600.
	world addMorph: browser
]

{ #category : 'helpers' }
ClyPackageFilterTest >> startAlarmsOf: aWorld [
	"Run the alarms once, as the UI loop of a running world does, so that the world knows the current time"

	aWorld worldState triggerAlarmsBefore: Time millisecondClockValue
]

{ #category : 'running' }
ClyPackageFilterTest >> tearDown [

	browser packageView table cleanupFilter.
	(ClyFullBrowserMorph classVariableNamed: #DefaultPackageFilter) value: savedDefaultFilter.
	super tearDown
]

{ #category : 'tests' }
ClyPackageFilterTest >> testABrowserOpenedWithTheRememberedFilterFiltersWhenTyping [

	| second |
	browser packageView filterField textArea takeKeyboardFocus.
	self type: 'Morphic'.
	self assert: (ClyFullBrowserMorph classVariableNamed: #DefaultPackageFilter) value equals: 'Morphic'.
	second := ClyFullBrowserMorph new.
	second navigationEnvironment: browser navigationEnvironment.
	second plugins removeAll.
	second ensureInitialState.
	second extent: 800 @ 600.
	world addMorph: second.
	[
		second packageView filterField textArea takeKeyboardFocus.
		self type: '-Desktop'.
		self runAlarmsAfterAPause.
		self assert: second packageView filterField getText asString equals: 'Morphic-Desktop'.
		self assert: (second packageView table dataSource numberOfRows between: 1 and: 5) ] ensure: [
		second packageView table cleanupFilter ]
]

{ #category : 'tests' }
ClyPackageFilterTest >> testClickingAndTypingInThePackageFilterOfADesktopFiltersThePackages [

	| desktop all |
	desktop := DesktopWorldMorph new.
	self startAlarmsOf: desktop.
	desktop extent: 1000 @ 800.
	world removeHand: hand.
	desktop addHand: hand.
	desktop activeHand: hand.
	desktop addMorph: browser.
	browser position: 10 @ 10.
	all := self packageRows.
	self clickAt: browser packageView filterField center.
	self assert: hand keyboardFocus identicalTo: browser packageView filterField textArea.
	self type: 'Morphic'.
	self assertPackageRowsAfterAPauseSatisfy: [ :rows | rows between: 1 and: all - 1 ].
	self assert: hand keyboardFocus identicalTo: browser packageView filterField textArea.
	self type: '-Desktop'.
	self assert: browser packageView filterField getText asString equals: 'Morphic-Desktop'.
	self assertPackageRowsAfterAPauseSatisfy: [ :rows | rows between: 1 and: 5 ]
]

{ #category : 'tests' }
ClyPackageFilterTest >> testTypingAfterANewPackageQueryFiltersThePackages [

	| all |
	all := self packageRows.
	browser packageView filterField textArea takeKeyboardFocus.
	self type: 'Morphic'.
	self assertPackageRowsAfterAPauseSatisfy: [ :rows | rows between: 1 and: all - 1 ].
	browser switchToPackages.
	browser packageView filterField setText: ''.
	browser packageView filterField textArea takeKeyboardFocus.
	self type: 'Morphic-Desktop'.
	self assertPackageRowsAfterAPauseSatisfy: [ :rows | rows between: 1 and: 5 ]
]

{ #category : 'tests' }
ClyPackageFilterTest >> testTypingInThePackageFilterFiltersThePackages [

	| all |
	all := self packageRows.
	browser packageView filterField textArea takeKeyboardFocus.
	self type: 'Morphic-Desktop'.
	self assert: browser packageView filterField getText asString equals: 'Morphic-Desktop'.
	self assertPackageRowsAfterAPauseSatisfy: [ :rows | rows between: 1 and: all - 1 ]
]

{ #category : 'tests' }
ClyPackageFilterTest >> testTypingRightAfterANewPackageQueryFiltersThePackages [

	browser packageView filterField textArea takeKeyboardFocus.
	self type: 'Morphic'.
	"The filter still waits for a pause in typing when the query changes"
	browser switchToPackages.
	browser packageView filterField textArea takeKeyboardFocus.
	self type: '-Desktop'.
	self assertPackageRowsAfterAPauseSatisfy: [ :rows | rows between: 1 and: 5 ].
	self type: '-Tests'.
	self assertPackageRowsAfterAPauseSatisfy: [ :rows | rows = 1 ]
]

{ #category : 'helpers' }
ClyPackageFilterTest >> type: aString [
	"Send what OSWindow sends for each character: a key down with its key, then a key stroke without one"

	aString do: [ :each |
		#( #keyDown #keystroke ) do: [ :type |
			| event |
			event := KeyboardEvent new
				         setType: type
				         buttons: 0
				         position: 0 @ 0
				         keyValue: each asInteger
				         charCode: each asInteger
				         hand: hand
				         stamp: 0.
			type = #keyDown ifTrue: [ (KeyboardKey fromCharacter: each ifNone: [ nil ]) ifNotNil: [ :key | event key: key ] ].
			hand handleEvent: event ] ]
]
