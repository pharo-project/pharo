"
Regression tests for ZnUTF8Encoder U+FFFF byte count, overlong 4-byte U+FFFF rejection, mid-stream U+FEFF preservation, and ZnUTF16Encoder unpaired surrogates and mid-stream / ignoreByteOrderMark=false endianness preservation.
"
Class {
	#name : 'ZnUTFEncoderBatch1RegressionTest',
	#superclass : 'TestCase',
	#category : 'Zinc-Character-Encoding-Tests-Base',
	#package : 'Zinc-Character-Encoding-Tests',
	#tag : 'Base'
}

{ #category : 'private' }
ZnUTFEncoderBatch1RegressionTest >> decodeTransientBufferTrackingIn: weakBuffer [

	| transientBytes |
	transientBytes := ByteArray new: 262144 withAll: 65.
	weakBuffer at: 1 put: transientBytes.
	self assert: transientBytes utf8Decoded size equals: 262144
]

{ #category : 'tests' }
ZnUTFEncoderBatch1RegressionTest >> testDefaultUTF8EncoderPreservesMidStreamFEFFAcrossInterleavedStreamsAndReleasesBuffers [

	| header text readers combinedStream firstSection secondSection weakBuffer |
	header := 'HTTP/1.1 200 OK' asByteArray , #[ 13 10 13 10 ].
	text := String
		        with: $A
		        with: (Character value: 16rFEFF)
		        with: $B.
	readers := (1 to: 60) collect: [ :idx |
		           | raw |
		           raw := (header , (ZnUTF8Encoder new encodeStringWithByteOrderMark: text)) readStream.
		           raw next: header size.
		           (idx even
			            ifTrue: [ ZnCharacterReadStream on: raw ]
			            ifFalse: [ ZnCharacterReadStream on: raw encoding: ZnCharacterEncoder default ]) ].
	readers do: [ :each | self assert: each next equals: $A ].
	100 timesRepeat: [
		self assert: 'interleaved' utf8Encoded utf8Decoded equals: 'interleaved' ].
	readers do: [ :each |
		self assert: each next equals: (Character value: 16rFEFF).
		self assert: each next equals: $B.
		self assert: each atEnd ].

	"Two consecutive BOM-prefixed text sections on one binary stream both strip their leading BOM"
	combinedStream := ((ZnUTF8Encoder new encodeStringWithByteOrderMark: text)
		                   , (ZnUTF8Encoder new encodeStringWithByteOrderMark: text)) readStream.
	firstSection := ZnCharacterReadStream on: combinedStream.
	self assert: (firstSection next: 3) equals: text.
	secondSection := ZnCharacterReadStream on: combinedStream.
	self assert: secondSection upToEnd equals: text.

	weakBuffer := WeakArray new: 1.
	self decodeTransientBufferTrackingIn: weakBuffer.
	3 timesRepeat: [ Smalltalk garbageCollect ].
	self assert: weakBuffer first isNil
]

{ #category : 'tests' }
ZnUTFEncoderBatch1RegressionTest >> testLeadingBOMAfterBinaryHeaderOnPositionableStreamIsStripped [

	| header payload utf8Encoder utf8Bytes utf8Stream utf16Encoder utf16Bytes utf16Stream |
	header := 'HTTP/1.1 200 OK' asByteArray , #[ 13 10 13 10 ].
	payload := String
		           with: $A
		           with: (Character value: 16rFEFF)
		           with: $B.

	utf8Encoder := ZnUTF8Encoder new.
	utf8Bytes := header , (utf8Encoder encodeStringWithByteOrderMark: payload).
	utf8Stream := utf8Bytes readStream.
	utf8Stream next: header size.
	self
		assert: (ZnCharacterReadStream on: utf8Stream encoding: 'utf8') upToEnd
		equals: payload.

	utf16Encoder := ZnUTF16Encoder new.
	utf16Encoder beLittleEndian.
	utf16Bytes := header , (utf16Encoder encodeStringWithByteOrderMark: payload).
	utf16Stream := utf16Bytes readStream.
	utf16Stream next: header size.
	self
		assert: (ZnCharacterReadStream on: utf16Stream encoding: 'utf16') upToEnd
		equals: payload
]

{ #category : 'tests' }
ZnUTFEncoderBatch1RegressionTest >> testNonPositionableStreamsPreserveMidStreamFEFFAndFFFE [

	| nonPositionableClass utf8Stream utf8Codes utf16Stream utf16Codes |
	nonPositionableClass := Object newAnonymousSubclass.
	nonPositionableClass addInstVarNamed: 'inner'.
	nonPositionableClass compile: 'inner: aStream inner := aStream'.
	nonPositionableClass compile: 'next ^ inner next'.
	nonPositionableClass compile: 'atEnd ^ inner atEnd'.

	utf8Stream := nonPositionableClass new
		inner: #[ 16rEF 16rBB 16rBF 16r41 16rEF 16rBB 16rBF 16r42 ] readStream;
		yourself.
	utf8Codes := Array streamContents: [ :out |
		| encoder |
		encoder := ZnUTF8Encoder new.
		[ utf8Stream atEnd ] whileFalse: [
			out nextPut: (encoder nextCodePointFromStream: utf8Stream) ] ].
	self assertCollection: utf8Codes equals: #( 16r0041 16rFEFF 16r0042 ).

	utf16Stream := nonPositionableClass new
		inner: #[ 16r00 16r41 16rFF 16rFE 16r00 16r42 ] readStream;
		yourself.
	utf16Codes := Array streamContents: [ :out |
		| encoder |
		encoder := ZnUTF16Encoder new.
		[ utf16Stream atEnd ] whileFalse: [
			out nextPut: (encoder nextCodePointFromStream: utf16Stream) ] ].
	self assertCollection: utf16Codes equals: #( 16r0041 16rFFFE 16r0042 )
]

{ #category : 'tests' }
ZnUTFEncoderBatch1RegressionTest >> testPipeStreamSignalingPrimitiveFailedOnPositionDecodesAndHandlesBOM [

	| pipeClass asciiPipe bomPipe expected |
	pipeClass := Object newAnonymousSubclass.
	pipeClass addInstVarNamed: 'inner'.
	pipeClass compile: 'next ^ inner next'.
	pipeClass compile: 'atEnd ^ inner atEnd'.
	pipeClass compile: 'position PrimitiveFailed signal: ''#getPosition:'''.

	asciiPipe := pipeClass new.
	asciiPipe instVarNamed: #inner put: '1 + 2' asByteArray readStream.
	self
		assert: (ZnCharacterReadStream on: asciiPipe encoding: 'utf8') upToEnd
		equals: '1 + 2'.

	expected := String
		            with: $A
		            with: (Character value: 16rFEFF)
		            with: $B.
	bomPipe := pipeClass new.
	bomPipe
		instVarNamed: #inner
		put: (ZnUTF8Encoder new encodeStringWithByteOrderMark: expected) readStream.
	self
		assert: (ZnCharacterReadStream on: bomPipe encoding: 'utf8') upToEnd
		equals: expected
]

{ #category : 'tests' }
ZnUTFEncoderBatch1RegressionTest >> testUTF16IgnoreByteOrderMarkFalseDoesNotSwapEndianness [

	| encoder bytes decoded |
	encoder := ZnUTF16Encoder new.
	encoder beBigEndian.
	encoder ignoreByteOrderMark: false.
	bytes := #[ 16rFF 16rFE 16r00 16r41 ].
	decoded := encoder decodeAsCodePoints: bytes.
	self assert: encoder isBigEndian.
	self assertCollection: decoded equals: #( 16rFFFE 16r0041 )
]

{ #category : 'tests' }
ZnUTFEncoderBatch1RegressionTest >> testUTF16MidStreamFEFFAndFFFEDoNotStripOrSwapEndianness [

	| encoder text encoded decoded noncharBytes noncharCodePoints |
	encoder := ZnUTF16Encoder new.
	text := String
		        with: $A
		        with: (Character value: 16rFEFF)
		        with: $B.
	encoded := encoder encodeStringWithByteOrderMark: text.
	decoded := encoder decodeBytes: encoded.
	self assert: decoded equals: text.

	noncharBytes := #[ 16r00 16r41 16rFF 16rFE 16r00 16r42 ].
	noncharCodePoints := encoder decodeAsCodePoints: noncharBytes.
	self assert: encoder isBigEndian.
	self assertCollection: noncharCodePoints equals: #( 16r0041 16rFFFE 16r0042 )
]

{ #category : 'tests' }
ZnUTFEncoderBatch1RegressionTest >> testUTF16RejectsUnpairedLeadAndTrailSurrogates [

	| encoder |
	encoder := ZnUTF16Encoder new.
	self
		should: [ encoder decodeBytes: #[ 16rDC 16r00 ] ]
		raise: ZnCharacterEncodingError.
	self
		should: [ encoder decodeBytes: #[ 16rD8 16r00 16r00 16r41 ] ]
		raise: ZnCharacterEncodingError.
	self
		should: [ encoder encodedByteCountForCodePoint: 16rD800 ]
		raise: ZnCharacterEncodingError
]

{ #category : 'tests' }
ZnUTFEncoderBatch1RegressionTest >> testUTF8EncodedByteCountAndOverlongForUFFFF [

	| encoder maxBmp |
	encoder := ZnUTF8Encoder new.
	maxBmp := Character value: 16rFFFF.
	self
		assert: (encoder encodedByteCountFor: maxBmp)
		equals: (encoder encodeString: maxBmp asString) size.
	self assert: (encoder encodedByteCountForCodePoint: 16rFFFF) equals: 3.
	self assert: (encoder encodedByteCountForCodePoint: 16r10000) equals: 4.
	self
		should: [ encoder decodeBytes: #[ 16rF0 16r8F 16rBF 16rBF ] ]
		raise: ZnInvalidUTF8
]

{ #category : 'tests' }
ZnUTFEncoderBatch1RegressionTest >> testUTF8PreservesMidStreamAndTrailingFEFFWhileSkippingLeadingBOM [

	| encoder midText trailingText |
	encoder := ZnUTF8Encoder new.
	midText := String
		           with: $A
		           with: (Character value: 16rFEFF)
		           with: $B.
	self
		assert: (encoder decodeBytes: (encoder encodeStringWithByteOrderMark: midText))
		equals: midText.
	trailingText := String
		                with: $A
		                with: (Character value: 16rFEFF).
	self
		assert: (encoder decodeBytes: (encoder encodeString: trailingText))
		equals: trailingText
]
