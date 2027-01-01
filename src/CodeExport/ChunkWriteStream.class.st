"
I am a write stream that write chunks of Strings. That is, pieces of text separated by

!!

symbols
"
Class {
	#name : 'ChunkWriteStream',
	#superclass : 'DecoratorStream',
	#instVars : [
		'flushChanges'
	],
	#category : 'CodeExport-Utilities',
	#package : 'CodeExport',
	#tag : 'Utilities'
}

{ #category : 'writing' }
ChunkWriteStream >> afterNexPut [

	flushChanges ifTrue: [ decoratedStream flush ]
]

{ #category : 'writing' }
ChunkWriteStream >> bang [

	decoratedStream nextPut: self terminatorMark
]

{ #category : 'reflective operations' }
ChunkWriteStream >> doesNotUnderstand: aMessage [
	"Forward message to decoree"

	^ aMessage sendTo: decoratedStream
]

{ #category : 'accessing' }
ChunkWriteStream >> duplicateTerminatorMarkOn: aString [
	"Append the argument, aString, to the receiver, doubling embedded ! terminators and adding a extra one"

	| string start bangIndex newStringStream |
	string := aString asString.
	start := 1.
	bangIndex := string indexOf: self terminatorMark startingAt: start.
	
	"We check the bang ahead, so we can avoid two allocations of the string!"
	(bangIndex = 0) 
		ifTrue: [ ^ string copyWith: self terminatorMark ].

	newStringStream := WriteStream on: (string species new: string size * 2).

	[ bangIndex = 0 ]
		whileFalse: [
			newStringStream
				next: bangIndex - start + 1
				putAll: string
				startingAt: start.

			newStringStream nextPut: self terminatorMark. "double it"
			start := bangIndex + 1.
			bangIndex := string indexOf: self terminatorMark startingAt: start ].

	newStringStream
		next: string size - start + 1
		putAll: string
		startingAt: start.

	newStringStream nextPut: self terminatorMark. "one extra"

	^ newStringStream contents
]

{ #category : 'accessing' }
ChunkWriteStream >> flushChanges: aBoolean [

	flushChanges := aBoolean
]

{ #category : 'initialization' }
ChunkWriteStream >> initialize [

	super initialize.
	flushChanges := true
]

{ #category : 'writing' }
ChunkWriteStream >> newLine [
	"The decorated stream can be a file stream, which does not understand #newLine"

	decoratedStream nextPutAll: String newLine
]

{ #category : 'accessing' }
ChunkWriteStream >> nextPut: aString [
	"Append the argument, aString, to the receiver, doubling embedded ! terminators and adding a extra one"

	| string |
	string := self duplicateTerminatorMarkOn: aString asString.

	decoratedStream
		next: string size
		putAll: string
		startingAt: 1.

	self afterNexPut
]

{ #category : 'accessing' }
ChunkWriteStream >> terminatorMark [
	^$!
]
