Extension { #name : 'OSEnvironment' }

{ #category : '*Deprecated14' }
OSEnvironment >> defaultEncoding [

	self
		deprecated: 'Use OSPlatform current defaultEncoding instead'
		in: #Pharo14
		transformWith: '`@rcv defaultEncoding' -> 'OSPlatform current defaultEncoding'.
	^ OSPlatform current defaultEncoding
]
