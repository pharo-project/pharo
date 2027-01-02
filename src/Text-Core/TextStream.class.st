"
I'm a Stream of Text objects. 

ex:

	|ts|
	ts := TextStream on: (Text new: 50).
 	ts nextPutAll: 'I ' asText.
	ts nextPutAll: 'love' asText allBold.
 	ts nextPutAll: ' Pharo'.
	TextMorph new 
		newContents: ts contents;
 		openInWindowLabeled: 'TextStream test'

Changing the runs of a text copies all of them. To stay fast on long texts, I keep the runs of what is written in the pending variables, and I write them in the text only when it is asked, or when the position moves back before their end. Until then, the runs of my collection are not up to date: `TextStream>>#flushPendingRuns` must be sent before reading them.

## Variables

### Instance variables

- **pendingLengths** (`OrderedCollection` of `Integer`): the lengths of the pending runs. Nil when no run is pending, as the next variables.
- **pendingAttributes** (`OrderedCollection` of `Array`): the attributes of each pending run.
- **pendingStart** (`Integer`): the position before the first character of the pending runs.
- **pendingEnd** (`Integer`): the position of the last character of the pending runs.
"
Class {
	#name : 'TextStream',
	#superclass : 'WriteStream',
	#instVars : [
		'pendingLengths',
		'pendingAttributes',
		'pendingStart',
		'pendingEnd'
	],
	#category : 'Text-Core-Base',
	#package : 'Text-Core',
	#tag : 'Base'
}

{ #category : 'private' }
TextStream >> addPendingRuns: aRunArray [

	aRunArray runsAndValuesDo: [ :length :attributes |
		(pendingAttributes isNotEmpty and: [ pendingAttributes last = attributes ])
			ifTrue: [ pendingLengths at: pendingLengths size put: pendingLengths last + length ]
			ifFalse: [
				pendingLengths addLast: length.
				pendingAttributes addLast: attributes ].
		pendingEnd := pendingEnd + length ]
]

{ #category : 'accessing' }
TextStream >> applyAttribute: att beginningAt: startPos [

	| lastRuns |
	self preparePendingRuns.
	startPos <= pendingStart ifTrue: [
		self flushPendingRuns.
		collection addAttribute: att from: startPos to: position.
		^ self ].
	lastRuns := self removePendingRunsFrom: startPos.
	lastRuns mapValues: [ :attributes | Text addAttribute: att toArray: attributes ].
	self addPendingRuns: lastRuns
]

{ #category : 'accessing' }
TextStream >> collection [

	self flushPendingRuns.
	^ super collection
]

{ #category : 'accessing' }
TextStream >> collection: aCollection [

	self forgetPendingRuns.
	super collection: aCollection
]

{ #category : 'accessing' }
TextStream >> contents [

	self flushPendingRuns.
	^ super contents
]

{ #category : 'private' }
TextStream >> flushPendingRuns [
	"Write in the text the runs that wait in the stream."

	pendingEnd ifNil: [ ^ self ].
	pendingLengths ifNotEmpty: [ collection runs: (collection runs copyReplaceFrom: pendingStart + 1 to: pendingEnd with: (RunArray runs: pendingLengths asArray values: pendingAttributes asArray)) ].
	self forgetPendingRuns
]

{ #category : 'private' }
TextStream >> forgetPendingRuns [

	pendingLengths := pendingAttributes := pendingStart := pendingEnd := nil
]

{ #category : 'accessing' }
TextStream >> next: anInteger putAll: aCollection startingAt: startIndex [

	^ self nextPutAll: (aCollection copyFrom: startIndex to: startIndex + anInteger - 1)
]

{ #category : 'accessing' }
TextStream >> nextPutAll: aCollection [
	"Optimized access to get around Text at:Put: overhead"

	| text newEnd |
	collection isText ifFalse: [ ^ super nextPutAll: aCollection ].
	text := aCollection asText.
	newEnd := position + text size.
	newEnd > writeLimit ifTrue: [ self growTo: newEnd + 10 ].
	self preparePendingRuns.
	collection string
		replaceFrom: position + 1
		to: newEnd
		with: text string
		startingAt: 1.
	self addPendingRuns: text runs.
	position := newEnd.
	^ aCollection
]

{ #category : 'initialization' }
TextStream >> on: aCollection [

	self forgetPendingRuns.
	super on: aCollection
]

{ #category : 'initialization' }
TextStream >> on: aCollection from: firstIndex to: lastIndex [

	self forgetPendingRuns.
	super on: aCollection from: firstIndex to: lastIndex
]

{ #category : 'accessing' }
TextStream >> originalContents [

	self flushPendingRuns.
	^ super originalContents
]

{ #category : 'copying' }
TextStream >> postCopy [

	super postCopy.
	pendingLengths := pendingLengths copy.
	pendingAttributes := pendingAttributes copy
]

{ #category : 'private' }
TextStream >> preparePendingRuns [
	"Make the pending runs end at the current position."

	(pendingEnd isNotNil and: [ position < pendingEnd ]) ifTrue: [ self flushPendingRuns ].
	pendingEnd ifNil: [
		pendingLengths := OrderedCollection new.
		pendingAttributes := OrderedCollection new.
		pendingStart := pendingEnd := position ].
	"The characters written one by one keep the attributes that the text has at their place."
	position > pendingEnd ifTrue: [ self addPendingRuns: (collection runs copyFrom: pendingEnd + 1 to: position) ]
]

{ #category : 'private' }
TextStream >> removePendingRunsFrom: startPosition [
	"Answer the removed runs. They are taken from the end, so the cost does not depend on the number of runs before them."

	| lengths attributes |
	lengths := OrderedCollection new.
	attributes := OrderedCollection new.
	[ pendingEnd >= startPosition ] whileTrue: [
		| length |
		length := pendingLengths last min: pendingEnd - startPosition + 1.
		lengths addFirst: length.
		attributes addFirst: pendingAttributes last.
		length = pendingLengths last
			ifTrue: [
				pendingLengths removeLast.
				pendingAttributes removeLast ]
			ifFalse: [ pendingLengths at: pendingLengths size put: pendingLengths last - length ].
		pendingEnd := pendingEnd - length ].
	^ RunArray runs: lengths values: attributes
]

{ #category : 'initialization' }
TextStream >> with: aCollection [

	self forgetPendingRuns.
	super with: aCollection
]

{ #category : 'private' }
TextStream >> withAttribute: att do: strmBlock [
	"Add text to the stream with a block and apply its text attribute"

	| start value |
	start := position + 1.
	value := strmBlock value.
	self applyAttribute: att beginningAt: start.
	^ value
]

{ #category : 'private' }
TextStream >> withAttributes: attributes do: streamBlock [
	"Add text to the stream with a block and apply its text attributes (in collection)"

	| start value |
	start := position + 1.
	value := streamBlock value.
	attributes do: [ :attribute | self applyAttribute: attribute beginningAt: start ].
	^ value
]
