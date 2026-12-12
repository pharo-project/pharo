"
I represent a completion entry that is management by a ECModel and shown in the ECMenuMorph as a menu entry.

Each of my subclass will represent a specific kind of entity. For example a globalvariable, self...
"
Class {
	#name : 'CoEntry',
	#superclass : 'Object',
	#traits : 'TProperties',
	#classTraits : 'TProperties classTrait',
	#instVars : [
		'contents',
		'node',
		'description',
		'displayedContents',
		'fetcherName'
	],
	#classVars : [
		'OriginDisplayed',
		'SpaceAfterCompletion'
	],
	#category : 'NECompletion-Model',
	#package : 'NECompletion',
	#tag : 'Model'
}

{ #category : 'instance creation' }
CoEntry class >> contents: aString node: aNode [
	^ self new contents: aString node: aNode
]

{ #category : 'class initialization' }
CoEntry class >> initialize [

	CoEntry deprecatedAliases: { #NECEntry } in: #Pharo14.
	CoGlobalEntry deprecatedAliases: { #NECGlobalEntry } in: #Pharo14.
CoSelectorEntry deprecatedAliases: { #NECSelectorEntry } in: #Pharo14.
CoEntry deprecatedAliases: { #NECEntry } in: #Pharo14.
CoTypingVisitor deprecatedAliases: { #NECTypingVisitor } in: #Pharo14.
CoLocalEntry deprecatedAliases: { #NECLocalEntry } in: #Pharo14.
CoClassVarEntry deprecatedAliases: { #NECClassVarEntry } in: #Pharo14.
CoSymbolEntry deprecatedAliases: { #NECSymbolEntry } in: #Pharo14.
CoCompletionSorter deprecatedAliases: { #NECNECmpletionSorter } in: #Pharo14.
CoEntryDescription deprecatedAliases: { #NECEntryDescription } in: #Pharo14.
CoInstVarEntry deprecatedAliases: { #NECInstVarEntry } in: #Pharo14.
CoVariableEntry deprecatedAliases: { #NECVariableEntry } in: #Pharo14.
CoSnippetEntry deprecatedAliases: { #NECSnippetEntry } in: #Pharo14.
CoCompletionItemSelected deprecatedAliases: { #NECNECmpletionItemSelected } in: #Pharo14.
CoAdHocUsageTracker deprecatedAliases: { #NECAdHocUsageTracker } in: #Pharo14.
CoSpecialVariableEntry deprecatedAliases: { #NECSpecialVariableEntry } in: #Pharo14.
]

{ #category : 'accessing' }
CoEntry class >> originDisplayed: aBoolean [

	OriginDisplayed := aBoolean
]

{ #category : 'accessing' }
CoEntry class >> spaceAfterCompletion [

	^ SpaceAfterCompletion
]

{ #category : 'accessing' }
CoEntry class >> spaceAfterCompletion: aBoolean [

	SpaceAfterCompletion := aBoolean
]

{ #category : 'operations' }
CoEntry >> <= aECEntry [
	^ contents <= aECEntry contents
]

{ #category : 'operations' }
CoEntry >> activateOn: aCompletionContext [

	| entryContents |
	"Log the usage"
	CoAdHocUsageTracker incrementUsageFor: self contents.
	
	"By default insert the contents of the entry instead of the token in the text editor"
	entryContents := self contents asSymbol separateKeywords.
	entryContents := (self class spaceAfterCompletion
				ifTrue: [ entryContents , ' ' ]
				ifFalse: [ entryContents ]).
	aCompletionContext replaceTokenInEditorWith: entryContents
]

{ #category : 'matching' }
CoEntry >> beginsWith: aString [

	^ self contents beginsWith: aString
]

{ #category : 'private' }
CoEntry >> browseCompletionItem [
	self subclassResponsibility
]

{ #category : 'accessing' }
CoEntry >> contents [
	^ contents
]

{ #category : 'accessing' }
CoEntry >> contents: aString [
	contents := aString
]

{ #category : 'accessing' }
CoEntry >> contents: aString node: aNode [

	contents := aString.
	node := aNode
]

{ #category : 'detail information' }
CoEntry >> createDescription [
	
	^ CoEntryDescription label: self contents
]

{ #category : 'operations' }
CoEntry >> description [

	^ description ifNil: [ description := self createDescription ]
]

{ #category : 'accessing' }
CoEntry >> displayedContents [
	"displayedContents offers the possibility to display a different information in the menu than the one returned when the user select an entry. By default displayContents is delegating to contents."

	^ displayedContents ifNil: [ self contents ]
]

{ #category : 'accessing' }
CoEntry >> displayedContents: aString [ 
	"displayedContents offers the possibility to display a different information in the menu than the one returned when the user select an entry. By default displayContents is delegating to contents."

	displayedContents := aString
]

{ #category : 'accessing' }
CoEntry >> fetcher [

	^ fetcherName
]

{ #category : 'accessing' }
CoEntry >> fetcher: anObject [
	self
		deprecated: 'Use fetcherName: instead'
		on: '2026-04-11'
		in: #Pharo14
		transformWith: '`@rec fetcher: `@arg' -> '`@rec fetcherName: `@arg class name'.
	self fetcherName: anObject class name
]

{ #category : 'accessing' }
CoEntry >> fetcherName [
	
	^ fetcherName
]

{ #category : 'accessing' }
CoEntry >> fetcherName: aString [
	
	fetcherName := aString
]

{ #category : 'accessing' }
CoEntry >> hightlightSymbol [
	^nil
]

{ #category : 'accessing' }
CoEntry >> label [ 

	| typeString |
	typeString := self rawLabel.
	self originDisplayed ifTrue: [ typeString := typeString , ' from: ', self fetcher asString ].
	^ typeString
]

{ #category : 'accessing' }
CoEntry >> node [

	^ node
]

{ #category : 'accessing' }
CoEntry >> node: anObject [

	node := anObject
]

{ #category : 'accessing' }
CoEntry >> originDisplayed [

	^ OriginDisplayed ifNil: [ OriginDisplayed := false ]
]

{ #category : 'printing' }
CoEntry >> printOn: aStream [
	aStream
		nextPutAll: self class name;
		nextPut: $(;
		nextPutAll: contents;
		nextPut: $,.

	self hightlightSymbol ifNotNil: [ aStream nextPutAll: self hightlightSymbol ].

	aStream nextPut: $)
]

{ #category : 'accessing' }
CoEntry >> rawLabel [
	^ 'unknown'
]
