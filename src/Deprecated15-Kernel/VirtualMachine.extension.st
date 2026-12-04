Extension { #name : 'VirtualMachine' }

{ #category : '*Deprecated15-Kernel' }
VirtualMachine >> readEnvironmentVariable: encodedVariableName [
	"Gets the value of an environment variable called `encodedVariableName` already encoded but in ByteString form."

	self deprecated: 'Use OSPlatform current rawEnvironmentVariableAt:ifAbsent:' in: #Pharo15.
	"COMPATIBILITY, goes away with this method.
	This method's old contract wrongly passes encoded bytes in ByteStrings.
	#asByteArray and #asString do not encode or decode here: they only copy those bytes. Never do this elsewhere: encode and decode."
	^ (OSPlatform current rawEnvironmentVariableAt: encodedVariableName asByteArray ifAbsent: [ ^ nil ]) asString
]
