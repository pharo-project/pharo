"
I am a ByteArray test buffer whose #replaceFrom:to:with:startingAt: copies a snapshot of the source slice before mutating the receiver, matching C memmove semantics rather than relying on byte-by-byte forward overlap propagation.
"
Class {
	#name : 'InflateMemmoveByteArray',
	#superclass : 'ByteArray',
	#type : 'bytes',
	#category : 'Compression-Tests-Streams',
	#package : 'Compression-Tests',
	#tag : 'Streams'
}

{ #category : 'replacing' }
InflateMemmoveByteArray >> replaceFrom: start to: stop with: replacement startingAt: repStart [

	| count snapshot |
	count := stop - start + 1.
	count <= 0 ifTrue: [ ^ self ].
	snapshot := ByteArray new: count.
	1 to: count do: [ :i | snapshot at: i put: (replacement byteAt: repStart + i - 1) ].
	1 to: count do: [ :i | self byteAt: start + i - 1 put: (snapshot at: i) ].
	^ self
]

{ #category : 'private' }
InflateMemmoveByteArray >> species [

	^ self class
]
