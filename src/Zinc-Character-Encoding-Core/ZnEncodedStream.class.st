"
I am ZnEncodedStream, an abstract support class for read and write streams on an encoded binary stream.

Part of Zinc HTTP Components
"
Class {
	#name : 'ZnEncodedStream',
	#superclass : 'Object',
	#instVars : [
		'stream',
		'encoder'
	],
	#category : 'Zinc-Character-Encoding-Core',
	#package : 'Zinc-Character-Encoding-Core'
}

{ #category : 'accessing' }
ZnEncodedStream class >> defaultEncoder [
	^ ZnUTF8Encoder new
]

{ #category : 'testing' }
ZnEncodedStream class >> isAbstract [

	^ self == ZnEncodedStream
]

{ #category : 'instance creation' }
ZnEncodedStream class >> on: wrappedStream [
	^ self new
		on: wrappedStream;
		yourself
]

{ #category : 'instance creation' }
ZnEncodedStream class >> on: wrappedStream encoding: encoding [
	^ self new
		on: wrappedStream;
		encoding: encoding;
		yourself
]

{ #category : 'initialization' }
ZnEncodedStream >> close [
	stream close
]

{ #category : 'testing' }
ZnEncodedStream >> closed [
	^ stream closed
]

{ #category : 'accessing' }
ZnEncodedStream >> encoder [
	^ encoder ifNil: [ encoder := self class defaultEncoder ]
]

{ #category : 'initialization' }
ZnEncodedStream >> encoder: characterEncoder [
	encoder := characterEncoder == ZnUTF8Encoder default
		ifTrue: [ ZnUTF8Encoder new ]
		ifFalse: [ characterEncoder ]
]

{ #category : 'initialization' }
ZnEncodedStream >> encoding: encoding [
	self encoder: encoding asZnCharacterEncoder
]

{ #category : 'accessing' }
ZnEncodedStream >> flush [
	^ stream flush
]

{ #category : 'testing' }
ZnEncodedStream >> isBinary [
	^ false
]

{ #category : 'testing' }
ZnEncodedStream >> isStream [
  ^ true
]

{ #category : 'initialization' }
ZnEncodedStream >> on: wrappedStream [
	stream := wrappedStream
]

{ #category : 'accessing' }
ZnEncodedStream >> position [
	"Return the byte position in the underlying/wrapped binary stream, zero based.
	This is not a character based position! But it is always at the beginning of a code point."

	^ stream position
]

{ #category : 'accessing' }
ZnEncodedStream >> position: aPosition [
	stream position: aPosition
]

{ #category : 'accessing' }
ZnEncodedStream >> rawStream [
	"Answer the innermost stream wrapped by the receiver, e.g. a raw binary file stream,
	socket stream, or regular Read/WriteStream.
	Defer to the wrappedStream."

	^ self wrappedStream rawStream
]

{ #category : 'initialization' }
ZnEncodedStream >> reset [

	^ stream reset

]

{ #category : 'accessing' }
ZnEncodedStream >> setToEnd [
	stream setToEnd
]

{ #category : 'accessing' }
ZnEncodedStream >> size [
	^ stream size
]

{ #category : 'accessing' }
ZnEncodedStream >> truncate [
	stream truncate
]

{ #category : 'accessing' }
ZnEncodedStream >> truncate: anInteger [
	stream truncate: anInteger
]

{ #category : 'accessing' }
ZnEncodedStream >> wrappedStream [
	^ stream
]
