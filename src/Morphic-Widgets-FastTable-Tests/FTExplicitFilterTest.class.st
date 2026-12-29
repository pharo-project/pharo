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

{ #category : 'helpers' }
FTExplicitFilterTest >> filterProcesses [
	"Answer the live processes running the filter function"

	^ Process allInstances select: [ :process |
		  process isTerminated not and: [
			  (process suspendedContext ifNil: [ #(  ) ] ifNotNil: [ :context | context stack ]) anySatisfy: [ :each |
				  each receiver isKindOf: FTFilterFunction ] ] ]
]

{ #category : 'helpers' }
FTExplicitFilterTest >> runAlarmsAfterAPause [
	"Run the world's alarms as its UI loop does once the user stops typing"

	world worldState triggerAlarmsBefore: Time millisecondClockValue + 1000
]

{ #category : 'running' }
FTExplicitFilterTest >> setUp [

	super setUp.
	world := WorldMorph new.
	hand := HandMorph new.
	world addHand: hand.
	world activeHand: hand.
	"Run the alarms once, as the UI loop of a running world does, so that the world knows the current time"
	world worldState triggerAlarmsBefore: Time millisecondClockValue.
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

	table function cancelPendingFilter.
	super tearDown
]

{ #category : 'tests' }
FTExplicitFilterTest >> testCancellingThePendingFilterKeepsTheRows [

	table function field model setText: 'an'.
	table function cancelPendingFilter.
	self runAlarmsAfterAPause.
	self assert: table dataSource numberOfRows equals: 3
]

{ #category : 'tests' }
FTExplicitFilterTest >> testFilteringStartsNoProcess [

	table function field textArea takeKeyboardFocus.
	self type: 'an'.
	self runAlarmsAfterAPause.
	self assert: self filterProcesses isEmpty
]

{ #category : 'tests' }
FTExplicitFilterTest >> testLiveTypingInvalidThenValidRegexFilter [

	table enableFilter: FTRegexFilter.
	table explicitFunction.
	table function field model setText: '('.
	self runAlarmsAfterAPause.
	self assert: table dataSource numberOfRows equals: 0.

	table function field model setText: '(apple|banana)'.
	self runAlarmsAfterAPause.
	self assert: table dataSource numberOfRows equals: 2
]

{ #category : 'tests' }
FTExplicitFilterTest >> testSettingTheFilterTextFiltersTheRows [

	table function field model setText: 'an'.
	self runAlarmsAfterAPause.
	self assert: table dataSource numberOfRows equals: 1
]

{ #category : 'tests' }
FTExplicitFilterTest >> testSettingTheFilterTextTwiceFiltersTheRowsAgain [

	table function field model setText: 'an'.
	self runAlarmsAfterAPause.
	self assert: table dataSource numberOfRows equals: 1.
	table function field model setText: 'e'.
	self runAlarmsAfterAPause.
	self assert: table dataSource numberOfRows equals: 2
]

{ #category : 'tests' }
FTExplicitFilterTest >> testTheFilterWaitsForAPauseInTyping [

	table function field textArea takeKeyboardFocus.
	self type: 'an'.
	self assert: table dataSource numberOfRows equals: 3.
	self runAlarmsAfterAPause.
	self assert: table dataSource numberOfRows equals: 1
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
	self runAlarmsAfterAPause.
	self assert: table dataSource numberOfRows equals: 1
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
