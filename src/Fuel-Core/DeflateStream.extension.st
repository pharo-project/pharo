Extension { #name : 'DeflateStream' }

{ #category : '*Fuel-Core' }
DeflateStream >> nextBytesPutAll: aCollection [

	^ self nextPutAll: aCollection
]
