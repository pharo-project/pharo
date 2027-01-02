Extension { #name : 'String' }

{ #category : '*Morphic-Widgets' }
String >> asDraggableMorph [

	^ self asStringMorph
]

{ #category : '*Morphic-Widgets' }
String >> asMorph [
	"Answer the receiver as a StringMorph"

	^ StringMorph contents: self

"'bugs black blood' asMorph openInHand"
]

{ #category : '*Morphic-Widgets' }
String >> asStringMorph [
	"Answer the receiver as a StringMorph"

	^ StringMorph contents: self

"'bugs black blood' asStringMorph openInHand"
]

{ #category : '*Morphic-Widgets-Pluggable Widgets' }
String >> beginsWith: aString fromList: aMorph [

	^ self trimBoth asLowercase beginsWith: aString
]

{ #category : '*Morphic-Widgets-Widgets' }
String >> heightToDisplayInList: aList [

	^ aList font height
]

{ #category : '*Morphic-Widgets' }
String >> indentationIfBlank: aBlock [
	"Answer the number of leading tabs in the receiver.  If there are
	 no visible characters, pass the number of tabs to aBlock and return its value."
	
	| reader leadingTabs lastSeparator lineEndings tab ch |
	lineEndings := CharacterSet crlf.
	tab := Character tab.
	reader := self readStream.
	leadingTabs := 0.
	[ reader atEnd not and: [ (ch := reader next) = tab ] ] whileTrue: [ leadingTabs := leadingTabs + 1 ].
	lastSeparator := leadingTabs + 1.
	[ reader atEnd not and: [ ch isSeparator and: [ (lineEndings includes: ch) not ] ] ] whileTrue:
		[ lastSeparator := lastSeparator + 1.
		ch := reader next ].
	(lastSeparator = self size or: [ lineEndings includes: ch ]) ifTrue: [ ^ aBlock value: leadingTabs ].
	^ leadingTabs
]

{ #category : '*Morphic-Widgets-Widgets' }
String >> listRenderOn: aCanvas atRow: aRow bounds: bounds color: color backgroundColor: backgroundColor from: aMorph [

	aCanvas
		drawString: self
		in: bounds
		font: aMorph font
		color: color
]

{ #category : '*Morphic-Widgets' }
String class >> systemIconName [

	^ #string
]

{ #category : '*Morphic-Widgets-Widgets' }
String >> widthToDisplayInList: aList [

	^ aList font widthOfStringOrText: self contents
]
