Extension { #name : 'VirtualMachine' }

{ #category : '*Deprecated15-Kernel' }
VirtualMachine >> readEnvironmentVariable: encodedVariableName [
	"Gets the value of an environment variable called `encodedVariableName` already encoded but in ByteString form."

	self deprecated: 'Use OSPlatform current rawEnvironmentVariableAt:' in: #Pharo15.
	^ (OSPlatform current rawEnvironmentVariableAt: encodedVariableName asByteArray) ifNotNil: [ :value | value asString ]
]
