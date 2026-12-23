"
I am a minimal read-only Stream wrapper that intentionally does not implement #position, used to test decompression from non-positionable streams such as socket streams.
"
Class {
	#name : 'NonPositionableReadStreamMock',
	#superclass : 'Stream',
	#instVars : [
		'readStream'
	],
	#category : 'Compression-Tests-Streams',
	#package : 'Compression-Tests',
	#tag : 'Streams'
}

{ #category : 'instance creation' }
NonPositionableReadStreamMock class >> on: aCollection [

	^ self basicNew
		  on: aCollection;
		  yourself
]

{ #category : 'testing' }
NonPositionableReadStreamMock >> atEnd [

	^ readStream atEnd
]

{ #category : 'open/close' }
NonPositionableReadStreamMock >> close [

	readStream close
]

{ #category : 'accessing' }
NonPositionableReadStreamMock >> next [

	^ readStream next
]

{ #category : 'accessing' }
NonPositionableReadStreamMock >> next: anInteger [

	^ readStream next: anInteger
]

{ #category : 'accessing' }
NonPositionableReadStreamMock >> next: n into: aCollection startingAt: startIndex [

	^ readStream next: n into: aCollection startingAt: startIndex
]

{ #category : 'initialization' }
NonPositionableReadStreamMock >> on: aCollection [

	readStream := aCollection readStream
]
