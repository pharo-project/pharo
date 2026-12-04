Extension { #name : 'AbstractUnixPlatform' }

{ #category : '*System-OSEnvironments' }
AbstractUnixPlatform >> at: aKey encoding: anEncoding ifAbsent: aBlock [
	"Gets the value of an environment variable called `aKey`.
	Execute aBlock if absent.
	Use `anEncoding` to encode the arguments and return values.

	This is a *nix specific API.
	Rationale: In *nix systems (compared to windows systems) environment variables are stored as raw bytes and can be encoded in different forms."

	| result |
	result := self rawAt: (aKey encodeWith: anEncoding) ifAbsent: [ ^ aBlock value ].
	^ result decodeWith: anEncoding
]

{ #category : '*System-OSEnvironments' }
AbstractUnixPlatform >> at: aKey put: aValue encoding: anEncoding [
	"Sets the value of an environment variable called `aKey` to `aValue`.
	Use `anEncoding` to encode both arguments.

	This is a *nix specific API.
	Rationale: In *nix systems (compared to windows systems) environment variables are stored as raw bytes and can be encoded in different forms."

	^ self rawAt: (aKey encodeWith: anEncoding) put: (aValue encodeWith: anEncoding)
]

{ #category : '*System-OSEnvironments' }
AbstractUnixPlatform >> environ [
	"Return the array holding the environment variables, as pointers to their raw bytes"

	^ FFIExternalArray fromPointer: (ExternalAddress loadSymbol: 'environ' from: LibC) type: #'void*'
]

{ #category : '*System-OSEnvironments' }
AbstractUnixPlatform >> environAt: index [
	"Answer the entry at `index` of the environment, as a 'KEY=value' String, or nil past the last entry"

	"`environ` is libc's global `char **environ`: a C array of pointers, one per variable, each to a NUL-terminated 'KEY=value' string.
	The array has no size. A NULL pointer after the last entry marks its end, so a NULL entry means there are no more variables.
	The strings are raw bytes in the environment's encoding: read them up to their NUL, then decode them."

	| entry |
	entry := self environ at: index.
	entry isNull ifTrue: [ ^ nil ].
	^ entry bytesFromCString decodeWith: self environmentVariableEncoding
]

{ #category : '*System-OSEnvironments' }
AbstractUnixPlatform >> environmentVariableNamed: aKey put: aValue [
	"See super
	Uses a single encoding determined dynamically"

	^ self at: aKey put: aValue encoding: self defaultEncoding
]

{ #category : '*System-OSEnvironments' }
AbstractUnixPlatform >> environmentVariablesDo: aBlock [

	| index associationString |
	index := 1.
	[
	associationString := self environAt: index.
	associationString ifNil: [ ^ self ].
	self keysAndValuesDo: aBlock withAssociationString: associationString.
	index := index + 1 ] repeat
]

{ #category : '*System-OSEnvironments' }
AbstractUnixPlatform >> rawAt: anEncodedKey ifAbsent: aBlock [
	"Gets the value of an environment variable called `anEncodedKey` that is already encoded (i.e., it is a byte array).
	Execute aBlock if absent.

	This is a *nix specific API.
	Rationale: In *nix systems (compared to windows systems) environment variables are stored as raw bytes and can be encoded in different forms."

	^ (self rawEnvironmentVariableAt: anEncodedKey) ifNil: [ aBlock value ]
]

{ #category : '*System-OSEnvironments' }
AbstractUnixPlatform >> rawAt: anEncodedKey put: someBytes [
	"Sets the value of an environment variable called `anEncodedKey` to `someBytes`.
	Both arguments should be already encoded (i.e., they are byte arrays).

	This is a *nix specific API.
	Rationale: In *nix systems (compared to windows systems) environment variables are stored as raw bytes and can be encoded in different forms."

	^ self rawSetEnv: anEncodedKey , #[ 0 ] value: someBytes , #[ 0 ]
]

{ #category : '*System-OSEnvironments' }
AbstractUnixPlatform >> rawRemoveKey: anEncodedKey [
	"Removes an environment variable called `anEncodedKey` that is already encoded (i.e., it is a byte array).

	This is a *nix specific API.
	Rationale: In *nix systems (compared to windows systems) environment variables are stored as raw bytes and can be encoded in different forms."

	^ self rawUnsetEnv: anEncodedKey , #[ 0 ]
]

{ #category : '*System-OSEnvironments' }
AbstractUnixPlatform >> rawSetEnv: aNullTerminatedKey value: aNullTerminatedValue [
	"int setenv(const char *name, const char *value, int overwrite);
	Both arguments are null-terminated ByteArrays, passed to C as they are."

	^ self ffiCall: #( int setenv #( ByteArray aNullTerminatedKey #, ByteArray aNullTerminatedValue #, int 1 ) ) module: LibC
]

{ #category : '*System-OSEnvironments' }
AbstractUnixPlatform >> rawUnsetEnv: aNullTerminatedKey [
	"int unsetenv(const char *name);
	The argument is a null-terminated ByteArray, passed to C as it is."

	^ self ffiCall: #( int unsetenv #( ByteArray aNullTerminatedKey ) ) module: LibC
]

{ #category : '*System-OSEnvironments' }
AbstractUnixPlatform >> removeEnvironmentVariableNamed: key [
	"See super
	Uses a single encoding determined dynamically"

	^ self removeKey: key encoded: self defaultEncoding
]

{ #category : '*System-OSEnvironments' }
AbstractUnixPlatform >> removeKey: key encoded: anEncoding [
	"Removes the entry `aKey` from the environment variables.
	Use `anEncoding` to encode the arguments.

	This is a *nix specific API.
	Rationale: In *nix systems (compared to windows systems) environment variables are stored as raw bytes and can be encoded in different forms."

	^ self rawRemoveKey: (key encodeWith: anEncoding)
]

{ #category : '*System-OSEnvironments' }
AbstractUnixPlatform >> setEnv: nameString value: valueString [
	"int setenv(const char *name, const char *value, int overwrite);"

	^ self ffiCall: #( int setenv #( String nameString #, String valueString #, int 1 ) ) module: LibC
]
