Extension { #name : 'OSPlatform' }

{ #category : '*System-OSEnvironments' }
OSPlatform >> environmentVariableNamed: aKey ifAbsent: aBlock [
	"Gets the value of an environment variable called `aKey`. Execute aBlock if absent.
	As there is nowhere to look up the key just evaluate the given block"

	^ aBlock value
]

{ #category : '*System-OSEnvironments' }
OSPlatform >> environmentVariableNamed: aKey put: aValue [
	"Do nothing by default"

	
]

{ #category : '*System-OSEnvironments' }
OSPlatform >> environmentVariablesDo: aBlock [
	"Nothing by default"

	
]

{ #category : '*System-OSEnvironments' }
OSPlatform >> keysAndValuesDo: aBlock withAssociationString: associationString [
	| equalsIndex |
	equalsIndex := associationString indexOf: $=.
	aBlock
		value: (associationString first: equalsIndex-1)
		value: (associationString allButFirst: equalsIndex)
]

{ #category : '*System-OSEnvironments' }
OSPlatform >> rawEnvironmentVariableAt: anEncodedKey [
	"Answer the value of the environment variable called `anEncodedKey` as a ByteArray, or nil if there is no such variable.
	`anEncodedKey` is a ByteArray: UTF-8 on Windows, the platform encoding elsewhere. The answer comes in the same encoding.

	The VM primitive works on raw bytes.
	VMs without it fall back to #primitiveGetenv, which works on Strings and on Windows only supports ASCII."

	<primitive: 'primitiveGetEnvironmentAsByteArray' module: '' error: ec>
	^ (Smalltalk vm readEnvironmentVariable: anEncodedKey asString) ifNotNil: [ :value | value asByteArray ]
]

{ #category : '*System-OSEnvironments' }
OSPlatform >> removeEnvironmentVariableNamed: key [
	"Do nothing"

	
]

{ #category : '*System-OSEnvironments' }
OSPlatform >> setEnv: nameString value: valueString [
	"We do not support environment Variables. Do Nothing"
]
