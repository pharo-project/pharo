"
SUnit tests for basic in memory serialization
"
Class {
	#name : 'FLByteArrayBasicSerializationTest',
	#superclass : 'FLBasicSerializationTest',
	#category : 'Fuel-Core-Tests-Base',
	#package : 'Fuel-Core-Tests',
	#tag : 'Base'
}

{ #category : 'running' }
FLByteArrayBasicSerializationTest >> setUpStreamStrategy [ 
	streamStrategy := FLByteArrayStreamStrategy new
]

{ #category : 'tests' }
FLByteArrayBasicSerializationTest >> testLargeByteArray [
	"Larger than the buffer of the encoder, so it is written directly to the underlying stream"

	self assertSerializationEqualityOf: (ByteArray new: 100000 withAll: 42)
]

{ #category : 'tests' }
FLByteArrayBasicSerializationTest >> testLargeString [
	"Larger than the buffer of the encoder, so it is written directly to the underlying stream"

	self assertSerializationEqualityOf: (String new: 100000 withAll: $a)
]

{ #category : 'tests' }
FLByteArrayBasicSerializationTest >> testNextBytesPutAll [

	| stream |
	stream := WriteStream on: ByteArray new.
	stream nextPut: 1.
	stream nextBytesPutAll: #[ 2 3 ].
	stream nextBytesPutAll: 'ab'.
	self assert: stream position equals: 5.
	self assert: stream contents equals: #[ 1 2 3 97 98 ]
]
