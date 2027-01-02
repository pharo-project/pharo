"
SUnit tests for InflateStream and FastInflateStream LZ77 back-reference handling and bounds checks.
"
Class {
	#name : 'InflateStreamTest',
	#superclass : 'TestCase',
	#category : 'Compression-Tests-Streams',
	#package : 'Compression-Tests',
	#tag : 'Streams'
}

{ #category : 'helpers' }
InflateStreamTest >> rawDeflate: aByteArray [

	| gzipped |
	gzipped := ByteArray streamContents: [ :out |
		(GZipWriteStream on: out)
			nextPutAll: aByteArray;
			close ].
	^ gzipped copyFrom: 11 to: gzipped size - 8
]

{ #category : 'tests' }
InflateStreamTest >> testBackReferenceAtStartOfBlockRaisesError [
	"Fixed Huffman block with length 3, distance 1 at readLimit 0 must signal an invalid distance error rather than SubscriptOutOfBounds."

	{ InflateStream. FastInflateStream } do: [ :streamClass |
		| caught |
		caught := nil.
		[ (streamClass on: #[ 3 2 0 ]) upToEnd ]
			on: Error
			do: [ :ex | caught := ex ].
		self assert: caught isNotNil.
		self deny: caught class equals: SubscriptOutOfBounds.
		self assert: caught messageText equals: 'Invalid distance' ]
]

{ #category : 'tests' }
InflateStreamTest >> testBackReferenceDistanceBeyondReadLimitRaisesError [
	"Fixed Huffman block with one literal (readLimit 1) followed by length 3, distance 2 must signal an invalid distance error rather than SubscriptOutOfBounds."

	{ InflateStream. FastInflateStream } do: [ :streamClass |
		| caught |
		caught := nil.
		[ (streamClass on: #[ 115 4 66 0 ]) upToEnd ]
			on: Error
			do: [ :ex | caught := ex ].
		self assert: caught isNotNil.
		self deny: caught class equals: SubscriptOutOfBounds.
		self assert: caught messageText equals: 'Invalid distance' ]
]

{ #category : 'tests' }
InflateStreamTest >> testInflateDoesNotWritePastReadLimit [

	{ InflateStream. FastInflateStream } do: [ :streamClass |
		| stream |
		stream := streamClass on: #[ 115 4 2 0 ].
		self assert: stream upToEnd asString equals: 'AAAA'.
		self assert: ((stream instVarNamed: #collection) copyFrom: 1 to: 6) equals: #[ 65 65 65 65 0 0 ] ]
]

{ #category : 'tests' }
InflateStreamTest >> testOverlappingBackReferenceOnByteArrayAndString [

	| pattern payload deflated stringPayload zippedString |
	pattern := #[ 10 20 30 40 50 ].
	payload := ByteArray new: 75000 streamContents: [ :out |
		15000 timesRepeat: [ out nextPutAll: pattern ] ].
	deflated := self rawDeflate: payload.

	{ InflateStream. FastInflateStream } do: [ :streamClass |
		self assert: (streamClass on: deflated) upToEnd equals: payload ].

	stringPayload := 'abcdefg' repeat: 500.
	zippedString := stringPayload zipped.
	self assert: zippedString unzipped equals: stringPayload
]

{ #category : 'tests' }
InflateStreamTest >> testOverlappingBackReferenceWithoutForwardReplacePropagation [

	| payloads |
	payloads := {
		('A' repeat: 300) asByteArray.
		('abc' repeat: 300) asByteArray.
		('01234567' repeat: 9000) asByteArray }.

	payloads do: [ :payload |
		| deflated memmoveInput |
		deflated := self rawDeflate: payload.
		memmoveInput := InflateMemmoveByteArray new: deflated size.
		1 to: deflated size do: [ :i | memmoveInput at: i put: (deflated at: i) ].
		{ InflateStream. FastInflateStream } do: [ :streamClass |
			| output |
			output := (streamClass on: memmoveInput) upToEnd asByteArray.
			self assert: output equals: payload ] ]
]
