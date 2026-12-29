"
handle holds a (typically 32-bit) pointer to an externally managed object.
"
Class {
	#name : 'FT2Handle',
	#superclass : 'FFIExternalObject',
	#classVars : [
		'RetainedParents',
		'RetainedParentsMutex',
		'RetainedParentsSession'
	],
	#pools : [
		'FT2Constants'
	],
	#category : 'FreeType-Base',
	#package : 'FreeType',
	#tag : 'Base'
}

{ #category : 'compiling' }
FT2Handle class >> compileAllFieldsInOrder [
	"Force the correct order of generation of FFI Bindings"
	"This used to be done in #startUp:, we keep it in case FTBindings are changed and have to be regenerated"
 	FTBitmap compileFields.
 	FTBitmapSize compileFields.
 	FTGeneric compileFields.
 	FTBBox compileFields.

 	FTCharMapRec compileFields.
 	FTGlyphSlotRec compileFields.
 	FTFaceRec compileFields
]

{ #category : 'resource retention' }
FT2Handle class >> releaseParentResource: aResource [
	aResource ifNil: [ ^ self ].
	self retainedParentsMutex critical: [
		| dict remaining |
		dict := self retainedParentsForCurrentSession.
		remaining := (dict at: aResource ifAbsent: [ ^ self ]) - 1.
		remaining <= 0
			ifTrue: [ dict removeKey: aResource ]
			ifFalse: [ dict at: aResource put: remaining ] ]
]

{ #category : 'resource retention' }
FT2Handle class >> retainParentResource: aResource [
	aResource ifNil: [ ^ self ].
	self retainedParentsMutex critical: [
		| dict |
		dict := self retainedParentsForCurrentSession.
		dict at: aResource put: (dict at: aResource ifAbsent: [ 0 ]) + 1 ]
]

{ #category : 'resource retention' }
FT2Handle class >> retainedParentsForCurrentSession [
	| session |
	session := SessionManager default currentSession.
	(RetainedParents isNil or: [ RetainedParentsSession ~~ session ])
		ifTrue: [
			RetainedParents := IdentityDictionary new.
			RetainedParentsSession := session ].
	^ RetainedParents
]

{ #category : 'resource retention' }
FT2Handle class >> retainedParentsMutex [
	^ RetainedParentsMutex ifNil: [ RetainedParentsMutex := Mutex new ]
]

{ #category : 'initialization' }
FT2Handle >> beNull [

	^ self handle beNull
]

{ #category : 'error handling' }
FT2Handle >> errorCode [

	^ FT2Library current errorCode
]

{ #category : 'error handling' }
FT2Handle >> errorString [

	^ FT2Library current errorString
]

{ #category : 'library path' }
FT2Handle >> ffiLibraryName [

	^ FT2FFILibrary
]

{ #category : 'initialization' }
FT2Handle >> initialize [

	self shouldNotImplement
]

{ #category : 'testing' }
FT2Handle >> isValid [

	^ self isNull not
]

{ #category : 'printing' }
FT2Handle >> printOn: aStream [

	| handleHex |
	super printOn: aStream.
	handle ifNil: [ ^ aStream nextPutAll: '<nil>' ].
	handleHex := (handle
		              unsignedLongAt: 1
		              bigEndian: EndianDetector isBigEndian) printStringHex.
	aStream
		nextPutAll: '<0x';
		nextPutAll: handleHex;
		nextPut: $>
]
