"
I define a filter function for a table. 
I respond to any alphanumeric element and I add a filter box to the  owner table. 

In general, my entry point is through #keyStroke:, because I intend to react to keyboard inputs in the owner table.

I save an initial data source if the user want to see some result already filter.

I wait for a short pause in typing before I filter the table. With this the user is able to type more than 1 letter before I filter. I wait with an alarm of the table's world, so I filter in the UI process.

/!\ To use me the data source must implement the method #newDataSourceMatching: aRegex
"
Class {
	#name : 'FTFilterFunction',
	#superclass : 'FTFieldFunction',
	#instVars : [
		'initialDataSource',
		'pattern',
		'filterClass'
	],
	#category : 'Morphic-Widgets-FastTable-Functions',
	#package : 'Morphic-Widgets-FastTable',
	#tag : 'Functions'
}

{ #category : 'updating' }
FTFilterFunction >> cancelPendingFilter [
	"Forget the filter waiting for a pause in typing"

	table world ifNotNil: [ :world | world removeAlarm: #filter for: self ]
]

{ #category : 'updating' }
FTFilterFunction >> colorText: aText [
	table dataSource numberOfRows ~= 0
		ifTrue: [ aText makeAllColor: self table theme textColor ]
		ifFalse: [ aText addAttribute: (TextColor new color: Color red) ].
	^ aText
]

{ #category : 'accessing' }
FTFilterFunction >> field [
	^ field
]

{ #category : 'updating' }
FTFilterFunction >> filter [
	pattern ifNil: [ ^ self ].

	table dataSource: (pattern ifEmpty: [ initialDataSource ] ifNotEmpty: [ initialDataSource newDataSourceMatching: (filterClass pattern: pattern) ]).
	table refresh.
	table deselectAll.

	self isExplicit
		ifTrue: [ self resizeWidget ]
]

{ #category : 'accessing' }
FTFilterFunction >> filterClass [
	^filterClass
]

{ #category : 'accessing' }
FTFilterFunction >> filterClass: aFTFilterClass [
	filterClass := aFTFilterClass
]

{ #category : 'updating' }
FTFilterFunction >> filterWith: aStringOrText [

	initialDataSource ifNil: [ self initializeFilter ]. "I do this in case the filter is use explicictly in the FT, at the first call the Filter will not be initialize."
	pattern := aStringOrText asString trimBoth.
	self scheduleFilter
]

{ #category : 'widget API' }
FTFilterFunction >> ghostText [
	^ 'Filter...'
]

{ #category : 'accessing' }
FTFilterFunction >> initialDataSource [
	^ initialDataSource
]

{ #category : 'accessing' }
FTFilterFunction >> initialDataSource: aDataSource [
	initialDataSource := aDataSource
]

{ #category : 'initialization' }
FTFilterFunction >> initialize [
	super initialize.
	filterClass := FTRegexFilter
]

{ #category : 'initialization' }
FTFilterFunction >> initializeFilter [

	initialDataSource := table dataSource
]

{ #category : 'event handling' }
FTFilterFunction >> keyDown: anEvent [
	self isExplicit ifTrue: [ ^false ].

	"If the user escape after a search, he want the full data source again so we reinitialize the table."
	(anEvent keyCharacter = Character escape and: [ initialDataSource isNotNil ])
		ifTrue: [ ^ self reinitializeTable ].
	^ false
]

{ #category : 'event handling' }
FTFilterFunction >> keyStroke: anEvent [
	self isExplicit ifTrue: [ ^false ].

	self showFilterFieldFromKeystrokeEvent: anEvent.
	^ true
]

{ #category : 'accessing' }
FTFilterFunction >> pattern [
	^pattern
]

{ #category : 'accessing' }
FTFilterFunction >> pattern: anObject [

	pattern := anObject
]

{ #category : 'updating' }
FTFilterFunction >> patternFromString: aString [
	" do not throw an error if the pattern is bad - important in case of auto-accepting"

	^ [ aString asRegexIgnoringCase ]
		on: RegexSyntaxError
		do: [ :ex |  ]
]

{ #category : 'initialization' }
FTFilterFunction >> reinitializeTable [
	table dataSource: initialDataSource.
	^ true
]

{ #category : 'initialization' }
FTFilterFunction >> reset [
	"self filter"
]

{ #category : 'updating' }
FTFilterFunction >> scheduleFilter [
	"Filter in the UI process once the user stops typing for 200 milliseconds. A table out of any world has no UI loop to wait in, so I filter right away."

	table world ifNil: [ self filter ] ifNotNil: [ :world |
		world removeAlarm: #filter for: self.
		world
			addAlarm: #filter
			withArguments: #(  )
			for: self
			at: Time millisecondClockValue + 200 ]
]

{ #category : 'private' }
FTFilterFunction >> showFilterFieldFromKeystrokeEvent: anEvent [
	| text ed |
	text := anEvent keyCharacter asString asText.
	self initializeFilter.
	self filterWith: text.
	ed := RubFloatingEditorBuilder new
		customizeEditorWith: [ :editor | editor bounds: (self table bottomLeft + (0 @ 2) corner: self table bottomRight + (0 @ (editor font height + 6))) ];
		withEditedContentsDo: [ :contents :editor |
			self filterWith: contents.
			editor setTextWith: (self colorText: contents) ].
	ed autoAccept: true.
	ed whenEditorEscapedDo:[self reinitializeTable ].
	ed openEditorWithContents: (self colorText: text)
]

{ #category : 'updating' }
FTFilterFunction >> textUpdated: anAnnouncement [
	self filterWith: field getTextFromModel
]
