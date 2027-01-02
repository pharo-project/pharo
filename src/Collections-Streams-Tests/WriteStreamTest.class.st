"
A trait for test purposes
"
Class {
	#name : 'WriteStreamTest',
	#superclass : 'ClassTestCase',
	#category : 'Collections-Streams-Tests-Base',
	#package : 'Collections-Streams-Tests',
	#tag : 'Base'
}

{ #category : 'testing' }
WriteStreamTest class >> shouldInheritSelectors [
	^ true
]

{ #category : 'coverage' }
WriteStreamTest >> classToBeTested [

	^ self streamClass
]

{ #category : 'instance creation' }
WriteStreamTest >> newStream [
	^ self newStreamOn: String new
]

{ #category : 'instance creation' }
WriteStreamTest >> newStreamOn: aCollection [
	^ self streamClass on: aCollection
]

{ #category : 'accessing' }
WriteStreamTest >> streamClass [
	^ WriteStream
]

{ #category : 'accessing' }
WriteStreamTest >> string [
	^ 'testing'
]

{ #category : 'accessing' }
WriteStreamTest >> stringSize [
	^ self string size
]

{ #category : 'tests' }
WriteStreamTest >> testEnsureASpace [
	| stream |
	stream := self newStream.
	stream nextPutAll: 'this is a test'.
	stream ensureASpace.
	stream nextPutAll: 'for WriteStreamTest'.
	self assert: stream contents equals: 'this is a test for WriteStreamTest'.

	"Manually put a space and verify there are no 2 consecutive spaces"
	stream := self newStream.
	stream nextPutAll: 'this is a test '.
	stream ensureASpace.
	stream nextPutAll: 'for WriteStreamTest'.
	self assert: stream contents equals: 'this is a test for WriteStreamTest'
]

{ #category : 'tests' }
WriteStreamTest >> testEnsureASpace2 [
	| stream |
	stream := self newStream.
	stream ensureASpace.
	self assert: stream contents equals: ' '
]

{ #category : 'tests' }
WriteStreamTest >> testEnsureEndsWith [

	| stream |
	stream := self newStream.
	stream nextPutAll: 'this is a test'.
	stream ensureEndsWith: Character cr.
	stream nextPutAll: 'for WriteStreamTest'.
	self assert: stream contents equals: (('this is a test' copyWith: Character cr), 'for WriteStreamTest').

	"Manually put a new line and verify there are no 2 new lines"
	stream := self newStream.
	stream nextPutAll: ('this is a test' copyWith: Character cr).
	stream ensureEndsWith: Character cr.
	stream nextPutAll: 'for WriteStreamTest'.
	self assert: stream contents equals: (('this is a test' copyWith: Character cr), 'for WriteStreamTest').

	"Test with a empty stream"
	stream := self newStream.
	stream ensureEndsWith: Character cr.
	self assert: stream contents equals: ''
]

{ #category : 'tests' }
WriteStreamTest >> testEnsureNoSpace [

	| stream |
	stream := self newStream.
	stream ensureNoSpace.

	self assert: stream contents equals: ''.

	stream nextPutAll: ' a '.
	stream ensureNoSpace.
	self assert: stream contents equals: ' a'.

	stream nextPutAll: 'b  '.
	stream ensureNoSpace.
	self assert: stream contents equals: ' ab'
]

{ #category : 'tests' }
WriteStreamTest >> testIsEmpty [
	| stream |
	stream := self newStream.
	self assert: stream isEmpty.
	stream nextPut: $a.
	self deny: stream isEmpty.
	stream reset.
	self deny: stream isEmpty
]

{ #category : 'tests' }
WriteStreamTest >> testLessThanLessThan [
	"Tests for #<< output operator shortcut on WriteStreams"

	self
		assert: (String streamContents: [ :out | out << $a << 'bcd' << $e ])
		equals: 'abcde'.
	self
		assert: (ByteArray streamContents: [ :out | out << 1 << #[2 3 4] << 5 ])
		equals: #[1 2 3 4 5].
	self
		assert: (Array streamContents: [ :out | out << 1 << #(2 3 4) asOrderedCollection << 5 ])
		equals: #(1 2 3 4 5).
	"no conversions, wrong element type"
	self should: [ String streamContents: [ :out | out << 1234 ] ] raise: Error.
	self should: [ ByteArray streamContents: [ :out | out << 1234 ] ] raise: Error
]

{ #category : 'tests' }
WriteStreamTest >> testNew [

	self should: [self streamClass new] raise: Error
]

{ #category : 'tests' }
WriteStreamTest >> testNextPut [
	| stream |
	stream := self newStream.
	self string
		withIndexDo: [ :each :i |
			self
				assert: (stream nextPut: each) equals: each;
				assert: stream position equals: i;
				assert: stream contents equals: (self string first: i) ]
]

{ #category : 'tests' }
WriteStreamTest >> testNextBytesPutAllCopiesTheBytesOfAString [

	| stream |
	stream := self newStreamOn: ByteArray new.
	self assert: (stream nextBytesPutAll: 'ab') equals: 'ab'.
	stream nextBytesPutAll: #[ 99 ].
	self assert: stream contents equals: #[ 97 98 99 ]
]

{ #category : 'tests' }
WriteStreamTest >> testNextBytesPutAllGrowsTheCollection [

	| stream bytes |
	bytes := ((1 to: 1000) collect: [ :each | each \\ 256 ]) asByteArray.
	stream := self newStreamOn: (ByteArray new: 2).
	stream nextBytesPutAll: bytes.
	self assert: stream contents equals: bytes
]

{ #category : 'tests' }
WriteStreamTest >> testNextBytesPutAllWritesOtherCollectionsElementByElement [
	"A Set and an OrderedCollection have the same instSpec, but their bytes cannot be copied"

	| stream |
	stream := self newStreamOn: OrderedCollection new.
	stream nextBytesPutAll: (Set with: 1).
	self assert: stream contents asArray equals: #( 1 )
]

{ #category : 'tests' }
WriteStreamTest >> testNextPutAll [
	| stream |
	stream := self newStream.
	self
		assert: (stream nextPutAll: self string) equals: self string;
		assert: stream position equals: self stringSize;
		assert: stream contents equals: self string
]

{ #category : 'tests' }
WriteStreamTest >> testNextPutAllByteArrayOnStringRaisesError [

	self should: [ self newStream nextPutAll: #[ 200 98 ] ] raise: Error
]

{ #category : 'tests' }
WriteStreamTest >> testNextPutAllStartingAtSymbolOnString [

	| stream |
	stream := self newStream.
	stream nextPutAll: 'a'.
	stream next: 3 putAll: #xbcdy startingAt: 2.
	self assert: stream contents equals: 'abcd'.
	self assert: stream contents class equals: ByteString
]

{ #category : 'tests' }
WriteStreamTest >> testNextPutAllStartingAtWideSymbolOnString [

	| stream wideSymbol |
	wideSymbol := (WideString with: $x with: $b with: (Character value: 300)) asSymbol.
	stream := self newStream.
	stream nextPutAll: 'a'.
	stream next: 2 putAll: wideSymbol startingAt: 2.
	self assert: stream contents equals: (WideString with: $a with: $b with: (Character value: 300))
]

{ #category : 'tests' }
WriteStreamTest >> testNextPutAllSymbolOnString [

	| stream |
	stream := self newStream.
	stream nextPutAll: 'abc'; nextPutAll: #def; nextPutAll: #ghi.
	self assert: stream contents equals: 'abcdefghi'.
	self assert: stream contents class equals: ByteString
]

{ #category : 'tests' }
WriteStreamTest >> testNextPutAllWideSymbolOnString [

	| stream wideSymbol |
	wideSymbol := (WideString with: $b with: (Character value: 300)) asSymbol.
	stream := self newStream.
	stream nextPutAll: 'a'; nextPutAll: wideSymbol.
	self assert: stream contents equals: (WideString with: $a with: $b with: (Character value: 300))
]

{ #category : 'tests' }
WriteStreamTest >> testOn [
	| collection stream |
	collection := String new.
	stream := self streamClass on: collection.
	self
		assert: stream originalContents identicalTo: collection;
		assert: stream position isZero;
		assert: stream contents isEmpty;
		assert: stream size isZero
]

{ #category : 'tests' }
WriteStreamTest >> testOnFromTo [
	| stream |
	stream := self streamClass on: self string , self string from: self stringSize + 1 to: self stringSize * 2.
	self
		assert: stream originalContents equals: self string , self string;
		assert: stream position equals: self stringSize;
		assert: stream contents equals: self string;
		assert: stream size equals: self stringSize * 2
]

{ #category : 'tests' }
WriteStreamTest >> testPosition [
	| stream |
	stream := self newStream.
	stream nextPutAll: self string.
	0 to: self stringSize do: [ :i |
		self
			assert: stream position equals: self stringSize;
			assert: (stream position: i) identicalTo: stream;
			assert: stream position equals: i;
			assert: stream contents equals: (self string first: i).
		stream position: self stringSize ].
	self should: [ stream position: -1 ] raise: Error.
	self should: [ stream position: self stringSize + 1 ] raise: Error
]

{ #category : 'tests' }
WriteStreamTest >> testSetToEnd [
	| stream |
	stream := self newStream.
	self
		assert: stream setToEnd identicalTo: stream;
		assert: stream position isZero;
		assert: stream contents isEmpty.
	stream nextPutAll: self string.
	self stringSize - 1 to: 0 by: -1 do: [ :i |
		stream position: i.
		self
			assert: stream setToEnd identicalTo: stream;
			assert: stream position equals: self stringSize;
			assert: stream contents equals: self string ]
]

{ #category : 'tests' }
WriteStreamTest >> testWith [
	"like on: except it starts writing at the end of its argument collection,
	and the initial position is the collection size and the initial contents
	is the collection"

	| stream |
	stream := self streamClass with: self string.
	self
		assert: stream originalContents equals: self string;
		assert: stream position equals: self stringSize;
		assert: stream contents equals: self string;
		assert: stream size equals: self stringSize
]

{ #category : 'tests' }
WriteStreamTest >> testWithFromTo [
	"like with: except it paritions its argument collection first using the
	from:/to: indexes"

	| stream |
	stream := self streamClass with: self string , self string from: 1 to: self stringSize.
	self
		assert: stream originalContents equals: self string;
		assert: stream position equals: self stringSize;
		assert: stream contents equals: self string;
		assert: stream size equals: self stringSize
]

{ #category : 'tests' }
WriteStreamTest >> testWriteStreamWithOrderedCollectionAndSet [
	"This is a regression test showing a bug that got introduce at some point in Pharo."

	| set stream |
	set := Set withAll: { 1. 2. 3 }.
	stream := self newStreamOn: OrderedCollection new.

	stream nextPutAll: set.

	self assertCollection: stream contents equals: (OrderedCollection withAll: { 1. 2. 3 })
]
