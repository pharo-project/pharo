"
I am ZnUTF16Encoder, a concrete subclass of ZnCharacterEncoder.
I implement the variable length UTF-16 encoding and decoding of Unicode according to RFC 2781.

Wikipedia reference http://en.wikipedia.org/wiki/UTF-16

Part of Zinc HTTP Components.

"
Class {
	#name : 'ZnUTF16Encoder',
	#superclass : 'ZnEndianSensitiveUTFEncoder',
	#category : 'Zinc-Character-Encoding-Core',
	#package : 'Zinc-Character-Encoding-Core'
}

{ #category : 'accessing' }
ZnUTF16Encoder class >> handlesEncoding: string [
	"Return true when my instances handle the encoding described by string"

	^ self knownEncodingIdentifiers includes: (self canonicalEncodingIdentifier: string)
]

{ #category : 'accessing' }
ZnUTF16Encoder class >> knownEncodingIdentifiers [
	^ #( 'utf16' 'utf16be' 'utf16le' )
]

{ #category : 'private' }
ZnUTF16Encoder >> back16BitWordOnStream: stream [
	| firstByte secondByte |
	firstByte := stream back.
	secondByte := stream back.
	^ self isBigEndian
		ifTrue: [ secondByte + (firstByte << 8) ]
		ifFalse: [ firstByte + (secondByte << 8) ]
]

{ #category : 'encoding - decoding' }
ZnUTF16Encoder >> backOnStream: stream [
	"Move back one character on stream"

	| word |
	word := self back16BitWordOnStream: stream.
	(word between: 16rDC00 and: 16rDFFF)
		ifTrue: [
			self back16BitWordOnStream: stream ]
]

{ #category : 'accessing' }
ZnUTF16Encoder >> byteOrderMarkLE [
	"My little endian sequence of the Unicode BOM. See #byteOrderMark"
	
	^ 16rFFFE
]

{ #category : 'encoding - decoding' }
ZnUTF16Encoder >> encodedByteCountForCodePoint: codePoint [
	"Return how many bytes are needed to encode integer code point"

	codePoint < 0 ifTrue: [ ^ self errorOutsideRangeByteCount: codePoint ].
	(self isSurrogateCodePoint: codePoint)
		ifTrue: [ ^ self errorOutsideRangeByteCount: codePoint ].
	codePoint <= 65535 ifTrue: [ ^ 2 ].
	codePoint <= self maximumUTFCode ifTrue: [ ^ 4 ].
	^ self errorOutsideRangeByteCount: codePoint
]

{ #category : 'encoding - decoding' }
ZnUTF16Encoder >> ensureAtBeginOfCodePointOnStream: stream [
	"Ensure that the current position of stream is a the beginning of an encoded code point,
	if not move further backwards. This is necessary when a position in the binary stream is set,
	not knowing if that position is on a proper encoded character boundary."

	| word |
	"Each code point is encoded using words of 2 bytes, move backwards until our position is divisible by 2"
	[ stream position \\ 2 = 0 ] whileFalse: [ stream back ].
	"Now read the next word and back up"
	word := self read16BitWordFromStream: stream.
	self back16BitWordOnStream: stream.
	"If it is a low or trailing surrogate, move another word backwards until the high or leading surrogate"
	(word between: 16rDC00 and: 16rDFFF)
		ifTrue: [
			self back16BitWordOnStream: stream ]
]

{ #category : 'encoding - decoding' }
ZnUTF16Encoder >> forwardOnStream: stream [
	"Move forward one character on stream"

	| firstUnit |
	"Read the first 16-bit code unit because character are on 2 or 4 bytes."
	firstUnit := self read16BitWordFromStream: stream.
	(firstUnit between: 16rDC00 and: 16rDFFF)
		ifTrue: [ ^ self errorOutsideRange: firstUnit from: stream ].
	"If we have a leading surrogate code point, we need to read two more bytes."
	(firstUnit between: 16rD800 and: 16rDBFF) ifFalse: [ ^ self ].
	stream next ifNil: [ self errorIncompleteFrom: stream ].
	stream next ifNil: [ self errorIncompleteFrom: stream ]
]

{ #category : 'testing' }
ZnUTF16Encoder >> isFixedLength [
	"Return true when I am a fixed length encoding"

	^ false
]

{ #category : 'private' }
ZnUTF16Encoder >> isLeadingByteOrderMark: word from: stream wasNewStream: wasNewStream [

	(#( 16rFEFF 16rFFFE ) includes: word) ifFalse: [ ^ false ].
	self ignoreByteOrderMark ifFalse: [ ^ false ].
	^ (self
		   isAtLeadingByteOrderMarkAfterReading: 2
		   from: stream
		   wasNewStream: wasNewStream) and: [
		  self processByteOrderMark: word ]
]

{ #category : 'encoding - decoding' }
ZnUTF16Encoder >> nextCodePointFromStream: stream [
	"Read and return the next integer code point from stream"

	| word leadSurrogate trailSurrogate code wasNewStream |
	word := self read16BitWordFromStream: stream.
	wasNewStream := lastStream ~~ stream.
	wasNewStream ifTrue: [ lastStream := stream ].
	(self
		 isLeadingByteOrderMark: word
		 from: stream
		 wasNewStream: wasNewStream)
		ifTrue: [ word := self read16BitWordFromStream: stream ].
	(word between: 16rDC00 and: 16rDFFF)
		ifTrue: [ ^ self errorOutsideRange: word from: stream ].
	(word < 16rD800 or: [ word > 16rDBFF ]) ifTrue: [ ^ word ].
	leadSurrogate := word.
	trailSurrogate := self read16BitWordFromStream: stream.
	(trailSurrogate between: 16rDC00 and: 16rDFFF)
		ifFalse: [ ^ self errorOutsideRange: trailSurrogate from: stream ].
	code := (leadSurrogate - 16rD800) * 16r400 + (trailSurrogate - 16rDC00).
	^ 16r10000 + code
]

{ #category : 'encoding - decoding' }
ZnUTF16Encoder >> nextPutCodePoint: codePoint toStream: stream [
	"Write the encoding for integer code point to stream"

	| leadSurrogate trailSurrogate shifted |
	(self isSurrogateCodePoint: codePoint) 
		ifTrue: [ ^ self errorOutsideRange: codePoint to: stream ].
	codePoint <= 65535
		ifTrue: [
			^ self write16BitWord: codePoint toStream: stream ].
	codePoint <= self maximumUTFCode
		ifTrue: [
			shifted := codePoint - 16r10000.
			leadSurrogate := 16rD800 + (shifted // 16r400).
			trailSurrogate := 16rDC00 + (shifted \\ 16r400).
			self write16BitWord: leadSurrogate toStream: stream.
			self write16BitWord: trailSurrogate toStream: stream ]
		ifFalse: [
			^ self errorOutsideRange: codePoint to: stream ]
]

{ #category : 'private' }
ZnUTF16Encoder >> processByteOrderMark: word [
	^ (word = self byteOrderMark or: [ word = self byteOrderMarkLE ])
		ifTrue: [
			word = self byteOrderMarkLE 
				ifTrue: [ self swapEndianness ].
			true ]
		ifFalse: [ false ]
]

{ #category : 'private' }
ZnUTF16Encoder >> read16BitWordFromStream: stream [
	| firstByte secondByte |
	firstByte := stream next.
	secondByte := stream next.
	(firstByte isNil or: [ secondByte isNil ])
		ifTrue: [ ^ self errorIncompleteFrom: stream ].
	^ self isBigEndian
		ifTrue: [ secondByte + (firstByte << 8) ]
		ifFalse: [ firstByte + (secondByte << 8) ]
]

{ #category : 'encoding - decoding' }
ZnUTF16Encoder >> skipToBeginOfCodePointOnStream: stream [
	"Ensure that the current position of stream is a the beginning of an encoded code point,
	if not move further forward. This is necessary when a position in the binary stream is set,
	not knowing if that position is on a proper encoded character boundary."

	| word |
	"Each code point is encoded using words of 2 bytes, move forward until our position is divisible by 2"
	[ stream position \\ 2 = 0 ] whileFalse: [ stream next ].
	"Now read the next word and back up"
	word := self read16BitWordFromStream: stream.
	self back16BitWordOnStream: stream.
	"If it is a low or trailing surrogate, move another word forward until the high or leading surrogate"
	(word between: 16rDC00 and: 16rDFFF)
		ifTrue: [
			self read16BitWordFromStream: stream ]
]

{ #category : 'private' }
ZnUTF16Encoder >> write16BitWord: word toStream: stream [
	self isBigEndian
		ifTrue: [
			stream
				nextPut: (word byteAt: 2);
				nextPut: (word byteAt: 1) ]
		ifFalse: [
			stream
				nextPut: (word byteAt: 1);
				nextPut: (word byteAt: 2) ]
]
