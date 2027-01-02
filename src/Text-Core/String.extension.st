Extension { #name : 'String' }

{ #category : '*Text-Core' }
String >> asStringOrText [
	"Answer this string."

	^ self
]

{ #category : '*Text-Core' }
String >> asText [
	"Answer a Text whose string is the receiver."

	^Text fromString: self
]

{ #category : '*Text-Core' }
String >> encompassLine: anInterval [
	"Return an interval that includes anInterval, and that comprises one or several whole paragraphs in the receiver.
	Answer starts at the position following a line ending (or eventually 1) and ends before a line ending (or eventually at self size)
	See also encompassParagraph:"
	| left right |
	left := (self lastIndexOfAnyOf: CharacterSet crlf startingAt: anInterval first - 1 ifAbsent:[0]) + 1.
	right := (self indexOfAnyOf: CharacterSet crlf startingAt: (anInterval last max: anInterval first) ifAbsent: [self size+1])-1.
	^left to: right
]

{ #category : '*Text-Core' }
String >> encompassParagraph: anInterval [
	"Return an interval that includes anInterval, and that comprises one or several whole paragraphs in the receiver.
	Answer starts at the position following a line ending (or eventually 1) and ends at a line ending (or eventually at self size).
	See also #encompassLine:"
	| left right |
	left := (self lastIndexOfAnyOf: CharacterSet crlf startingAt: anInterval first - 1 ifAbsent:[0]) + 1.
	right := (self indexOfAnyOf: CharacterSet crlf startingAt: (anInterval last max: anInterval first) ifAbsent: [self size]).
	"A CR LF is a single line ending"
	(right < self size and: [ (self at: right) = Character cr and: [ (self at: right + 1) = Character lf ] ]) ifTrue: [ right := right + 1 ].
	^left to: right
]

{ #category : '*Text-Core' }
String >> endOfParagraphBefore: aNumber [
	"Return the index of the last line ending before position aNumber, or zero if this is the first paragraph.
	'ddd' endOfParagraphBefore: 3
	'dd
	d' endOfParagraphBefore: 4
	"
	^ self lastIndexOfAnyOf: CharacterSet crlf startingAt: aNumber - 1 ifAbsent: [ 0 ]
]
