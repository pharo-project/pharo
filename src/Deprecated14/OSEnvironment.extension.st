Extension { #name : 'OSEnvironment' }

{ #category : '*Deprecated14' }
OSEnvironment >> defaultEncoding [

	self deprecated: 'Use OSPlatform current defaultEncoding instead'.
	^ OSPlatform current defaultEncoding
]
