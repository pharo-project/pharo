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

{ #category : 'running' }
ClyPackageFilterTest >> setUp [

	| environment |
	super setUp.
	savedDefaultFilter := (ClyFullBrowserMorph classVariableNamed: #DefaultPackageFilter) value.
	(ClyFullBrowserMorph classVariableNamed: #DefaultPackageFilter) value: nil.
	world := WorldMorph new.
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
		40 timesRepeat: [ (second packageView table dataSource numberOfRows between: 1 and: 5) ifFalse: [ 50 milliSeconds wait ] ].
		self assert: second packageView filterField getText asString equals: 'Morphic-Desktop'.
		self assert: (second packageView table dataSource numberOfRows between: 1 and: 5) ] ensure: [
		second packageView table cleanupFilter ]
]

{ #category : 'tests' }
ClyPackageFilterTest >> testClickingAndTypingInThePackageFilterOfADesktopFiltersThePackages [

	| desktop all |
	desktop := DesktopWorldMorph new.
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
	self waitUntilPackageRowsSatisfy: [ :rows | rows between: 1 and: all - 1 ].
	self assert: hand keyboardFocus identicalTo: browser packageView filterField textArea.
	self type: '-Desktop'.
	self assert: browser packageView filterField getText asString equals: 'Morphic-Desktop'.
	self waitUntilPackageRowsSatisfy: [ :rows | rows between: 1 and: 5 ]
]

{ #category : 'tests' }
ClyPackageFilterTest >> testTypingAfterANewPackageQueryFiltersThePackages [

	| all |
	all := self packageRows.
	browser packageView filterField textArea takeKeyboardFocus.
	self type: 'Morphic'.
	self waitUntilPackageRowsSatisfy: [ :rows | rows between: 1 and: all - 1 ].
	browser switchToPackages.
	browser packageView filterField setText: ''.
	browser packageView filterField textArea takeKeyboardFocus.
	self type: 'Morphic-Desktop'.
	self waitUntilPackageRowsSatisfy: [ :rows | rows between: 1 and: 5 ]
]

{ #category : 'tests' }
ClyPackageFilterTest >> testTypingInThePackageFilterFiltersThePackages [

	| all |
	all := self packageRows.
	browser packageView filterField textArea takeKeyboardFocus.
	self type: 'Morphic-Desktop'.
	self assert: browser packageView filterField getText asString equals: 'Morphic-Desktop'.
	self waitUntilPackageRowsSatisfy: [ :rows | rows between: 1 and: all - 1 ]
]

{ #category : 'tests' }
ClyPackageFilterTest >> testTypingRightAfterANewPackageQueryFiltersThePackages [

	browser packageView filterField textArea takeKeyboardFocus.
	self type: 'Morphic'.
	"The filter process is in its delay, not waiting on its semaphore, when the query changes"
	browser switchToPackages.
	browser packageView filterField textArea takeKeyboardFocus.
	self type: '-Desktop'.
	self waitUntilPackageRowsSatisfy: [ :rows | rows between: 1 and: 5 ].
	300 milliSeconds wait.
	self type: '-Tests'.
	self waitUntilPackageRowsSatisfy: [ :rows | rows = 1 ]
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

{ #category : 'helpers' }
ClyPackageFilterTest >> waitUntilPackageRowsSatisfy: aBlock [
	"The filter runs in a background process after a short delay"

	40 timesRepeat: [
		(aBlock value: self packageRows) ifTrue: [ ^ self ].
		50 milliSeconds wait ].
	self fail: 'Package rows not filtered: ' , self packageRows printString
]
