"
An OSPlatform is an abstract representation of a 'OS platform'.
Platforms can be hierarchical, e.g., a ""general"" platform as superclass and more specific platforms as subclasses as long as the subclasses provide sufficient means to identify themselves.
The original implementation was for Tweak.

Current		holds the current OSPlatform subclass

Architectural considerations:
most platform specific methods that need to be added to the platform class should be in the form of extensions rather then adding them directly to this package. Otherwise the platform class will degenerate very quickly into a dependence hub for all kinds of sub systems.
"
Class {
	#name : 'OSPlatform',
	#superclass : 'Object',
	#classVars : [
		'Current'
	],
	#category : 'System-Platforms-Base',
	#package : 'System-Platforms',
	#tag : 'Base'
}

{ #category : 'accessing' }
OSPlatform class >> current [
	"Answer the current platform"

	^ Current
]

{ #category : 'system attributes' }
OSPlatform class >> currentVersion [
	"Return the version number string of the platform we're running on"

	^ (Smalltalk vm getSystemAttribute: 1002) asString
]

{ #category : 'private' }
OSPlatform class >> determineActivePlatform [
	"Look for the matching platform class"

	^ self allSubclasses detect: [ :any | any isActivePlatform ]
]

{ #category : 'testing' }
OSPlatform class >> isActivePlatform [
	"Answer whether the receiver is the active platform"
	^false
]

{ #category : 'system startup' }
OSPlatform class >> startUp: isImageStarting [
	"Determine the current platform."

	isImageStarting ifFalse: [ ^ self ].

	Current := self determineActivePlatform new
]

{ #category : 'visiting' }
OSPlatform >> accept: aVisitor [

	self subclassResponsibility
]

{ #category : 'environment' }
OSPlatform >> basicGetEnvRaw: anEncodedKeyString [
	"PRIVATE: Fallback of #rawEnvironmentVariableAt: for VMs without #primitiveGetEnvironmentAsByteArray.
	The primitive takes and answers ByteStrings holding the encoded bytes. Answer nil if there is no such variable."

	<primitive: 'primitiveGetenv' module: '' error: ec>
	^ self primitiveFailed
]

{ #category : 'private' }
OSPlatform >> basicRawEnvironmentVariableAt: anEncodedKey [
	"PRIVATE: Use #rawEnvironmentVariableAt:ifAbsent:.
	Answer the value of the environment variable called `anEncodedKey` as a ByteArray, or nil if there is no such variable.
	The primitive takes one argument, so the absent case cannot be a block here.

	VMs without #primitiveGetEnvironmentAsByteArray fall back to #primitiveGetenv, which on Windows only supports ASCII."

	"COMPATIBILITY, to remove once every supported VM has #primitiveGetEnvironmentAsByteArray.
	The old primitive wrongly takes and answers Strings instead of bytes.
	#asString and #asByteArray do not encode or decode here: they only copy the already-encoded bytes into and out of a ByteString.
	Never copy between Strings and ByteArrays like this elsewhere: encode and decode."

	<primitive: 'primitiveGetEnvironmentAsByteArray' module: '' error: ec>
	^ (self basicGetEnvRaw: anEncodedKey asString) ifNotNil: [ :value | value asByteArray ]
]

{ #category : 'accessing' }
OSPlatform >> current [
	^ self
]

{ #category : 'accessing' }
OSPlatform >> currentWorkingDirectoryPath [
	"We MUST decode raw bytes to support non-Ascii characters"
	^ self currentWorkingDirectoryRawPath decodeWith: self defaultEncoding
]

{ #category : 'accessing' }
OSPlatform >> currentWorkingDirectoryPathWithBuffer: aByteArray [
	<primitive: 'primitiveGetCurrentWorkingDirectory' module: '' error: ec>

	^ self primitiveFailed
]

{ #category : 'accessing' }
OSPlatform >> currentWorkingDirectoryPathWithBufferSize: aBufferSize [
	| buffer |
	buffer := ByteArray new: aBufferSize.
	^ self currentWorkingDirectoryPathWithBuffer: buffer
]

{ #category : 'accessing' }
OSPlatform >> currentWorkingDirectoryRawPath [
	"This method calls the method getPwdViaFFI with argument of a buffer size.
	By default it uses the defaultMaximumPathLength of each subclass as the buffer size.
	We return a raw byte array that should be decoded with the proper encoding."
	^ (self currentWorkingDirectoryPathWithBufferSize: self defaultMaximumPathLength) asByteArray
]

{ #category : 'accessing' }
OSPlatform >> defaultEncoding [

	^ ZnCharacterEncoder utf8
]

{ #category : 'accessing' }
OSPlatform >> defaultMaximumPathLength [
	"This method returns the default maximum path length for the getCurrentWorkingDirectory implementation"
	 ^self subclassResponsibility
]

{ #category : 'environment' }
OSPlatform >> environmentVariableEncoding [
	"The encoding of the bytes the VM reads environment variables in"

	^ self defaultEncoding
]

{ #category : 'environment' }
OSPlatform >> environmentVariableNamed: aKey ifAbsent: aBlock [
	"Gets the value of an environment variable called `aKey`. Execute aBlock if absent.
	Keys and values travel as bytes in #environmentVariableEncoding."

	| encoding |
	encoding := self environmentVariableEncoding.
	^ (self rawEnvironmentVariableAt: (aKey encodeWith: encoding) ifAbsent: [ ^ aBlock value ]) decodeWith: encoding
]

{ #category : 'accessing' }
OSPlatform >> family [
	"Returns a symbol specific to the platform family (MacOSX, Windows, Unix, RiscOS).
	This may need to be extended if there are new platforms added or significant differences within a platform family arise (as was the case between MacOS 9 and X)."

	self subclassResponsibility
]

{ #category : 'testing' }
OSPlatform >> isLinux [
	^ false
]

{ #category : 'testing' }
OSPlatform >> isMacOS [
	^ false
]

{ #category : 'testing' }
OSPlatform >> isMacOSX [
	^ false
]

{ #category : 'testing' }
OSPlatform >> isUnix [
	^ false
]

{ #category : 'testing' }
OSPlatform >> isUnix32 [
	^ false
]

{ #category : 'testing' }
OSPlatform >> isUnix64 [
	^ false
]

{ #category : 'testing' }
OSPlatform >> isWin32 [
	^ false
]

{ #category : 'testing' }
OSPlatform >> isWin64 [
	^ false
]

{ #category : 'testing' }
OSPlatform >> isWindows [
	^ false
]

{ #category : 'testing' }
OSPlatform >> isX11 [
	^ self windowSystemName = 'X11'
]

{ #category : 'accessing' }
OSPlatform >> lineEnding [

	^ self subclassResponsibility
]

{ #category : 'accessing' }
OSPlatform >> menuShortcutString [
	^ self subclassResponsibility
]

{ #category : 'accessing' }
OSPlatform >> name [
	"Return the name of the platform we're running on"

	^ Smalltalk vm operatingSystemName
]

{ #category : 'compatibility' }
OSPlatform >> platformFamily [
	^ self family
]

{ #category : 'compatibility' }
OSPlatform >> platformName [
	^ self name
]

{ #category : 'environment' }
OSPlatform >> rawEnvironmentVariableAt: anEncodedKey ifAbsent: aBlock [
	"Answer the value of the environment variable called `anEncodedKey` as a ByteArray. Execute aBlock if there is no such variable.
	`anEncodedKey` is a ByteArray in #environmentVariableEncoding. The answer comes in the same encoding."

	^ (self basicRawEnvironmentVariableAt: anEncodedKey) ifNil: [ aBlock value ]
]

{ #category : 'accessing' }
OSPlatform >> subtype [
	"Return the subType of the platform we're running on"

	^ (Smalltalk vm getSystemAttribute: 1003)
]

{ #category : 'accessing' }
OSPlatform >> version [
	"Return the version number string of the platform we're running on"

	^ self class currentVersion
]

{ #category : 'accessing' }
OSPlatform >> virtualKey: virtualKeyCode [
	"Subclass responsibility to override if necessary"
	^nil
]

{ #category : 'accessing' }
OSPlatform >> windowSystemName [
	"Return the name of the window system currently being used for display."

	^ Smalltalk vm getSystemAttribute: 1005
]
