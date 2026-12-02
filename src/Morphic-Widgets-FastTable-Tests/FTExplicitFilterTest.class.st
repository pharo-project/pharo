"
I check that typing in a table's explicit filter field filters its rows, on a world of my own.
"
Class {
	#name : 'FTExplicitFilterTest',
	#superclass : 'TestCase',
	#instVars : [
		'world',
		'hand',
		'table'
	],
	#category : 'Morphic-Widgets-FastTable-Tests',
	#package : 'Morphic-Widgets-FastTable-Tests'
}

{ #category : 'running' }
FTExplicitFilterTest >> setUp [

	super setUp.
	world := WorldMorph new.
	hand := HandMorph new.
	world addHand: hand.
	world activeHand: hand.
	table := FTTableMorph new
		         extent: 200 @ 200;
		         dataSource: (FTSimpleDataSource elements: #( #apple #banana #cherry ));
		         yourself.
	table enableFilter: FTSubstringFilter.
	table explicitFunction.
	world addMorph: table
]

{ #category : 'running' }
FTExplicitFilterTest >> tearDown [

	table function isEditingSemaphore ifNotNil: [ :semaphore | semaphore terminateProcess ].
	super tearDown
]

{ #category : 'tests' }
FTExplicitFilterTest >> testSettingTheFilterTextFiltersTheRows [

	table function field model setText: 'an'.
	self waitForRows: 1
]

{ #category : 'tests' }
FTExplicitFilterTest >> testSettingTheFilterTextTwiceFiltersTheRowsAgain [

	table function field model setText: 'an'.
	self waitForRows: 1.
	table function field model setText: 'e'.
	self waitForRows: 2
]

{ #category : 'tests' }
FTExplicitFilterTest >> testTypingALongPatternKeepsEveryCharacter [

	table function field textArea takeKeyboardFocus.
	self type: 'Morphic-Desktop'.
	self assert: table function field text asString equals: 'Morphic-Desktop'
]

{ #category : 'tests' }
FTExplicitFilterTest >> testTypingInTheFilterFieldFiltersTheRows [

	table function field textArea takeKeyboardFocus.
	self type: 'an'.
	self assert: table function field text asString equals: 'an'.
	self waitForRows: 1
]

{ #category : 'helpers' }
FTExplicitFilterTest >> type: aString [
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
FTExplicitFilterTest >> waitForRows: anInteger [
	"The filter runs in a background process after a short delay"

	20 timesRepeat: [
		table dataSource numberOfRows = anInteger ifTrue: [ ^ self ].
		50 milliSeconds wait ].
	self assert: table dataSource numberOfRows equals: anInteger
]
