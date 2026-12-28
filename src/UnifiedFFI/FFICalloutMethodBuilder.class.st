"
I build FFI method bytecodes for a call. 

"
Class {
	#name : 'FFICalloutMethodBuilder',
	#superclass : 'Object',
	#instVars : [
		'calloutAPI',
		'requestor',
		'sender',
		'signature',
		'functionResolutionStrategies',
		'library',
		'fixedArgumentCount'
	],
	#category : 'UnifiedFFI-Callouts',
	#package : 'UnifiedFFI',
	#tag : 'Callouts'
}

{ #category : 'instance creation' }
FFICalloutMethodBuilder class >> calloutAPI: aCalloutAPI [
	^ self basicNew
		initializeCalloutAPI: aCalloutAPI;
		yourself
]

{ #category : 'private' }
FFICalloutMethodBuilder class >> irBuilderClass [
	"This is provided for compatibility with older Pharo versions."

	^ OCIRBuilder
]

{ #category : 'accessing' }
FFICalloutMethodBuilder >> addFunctionResolveStrategy: aStrategy [
	functionResolutionStrategies add: aStrategy
]

{ #category : 'private' }
FFICalloutMethodBuilder >> argumentNames [

	^ self method argumentNames
]

{ #category : 'building' }
FFICalloutMethodBuilder >> build: aBlock [
	aBlock value: self.
	^ self generate
]

{ #category : 'accessing' }
FFICalloutMethodBuilder >> callType [
	self callingConvention = #cdecl ifTrue: [ ^ 0 ].
	self callingConvention = #stdcall ifTrue: [ ^ 1 ].

	self error: 'Invalid call convention!'
]

{ #category : 'accessing' }
FFICalloutMethodBuilder >> callingConvention [
	^ self calloutAPI callingConvention
]

{ #category : 'accessing' }
FFICalloutMethodBuilder >> calloutAPI [
	^ calloutAPI
]

{ #category : 'private - factory' }
FFICalloutMethodBuilder >> createFFICallout [
	^ FFICallout new
		sender: self sender;
		options: self calloutAPI options;
		yourself
]

{ #category : 'private - factory' }
FFICalloutMethodBuilder >> createFFICalloutLiteralFromSpec: functionSpec [

	^ self subclassResponsibility
]

{ #category : 'compatibility' }
FFICalloutMethodBuilder >> extractLibrary [
	"Obtain the library to use"
	| ffiLibrary |

	ffiLibrary := library ifNil: [sender receiver ffiLibrary].
	ffiLibrary := ffiLibrary isClass
		ifFalse: [ ffiLibrary asFFILibrary ]
		ifTrue: [ ffiLibrary uniqueInstance ].

	^ ffiLibrary
]

{ #category : 'accessing' }
FFICalloutMethodBuilder >> fixedArgumentCount [

	^ fixedArgumentCount
]

{ #category : 'accessing' }
FFICalloutMethodBuilder >> fixedArgumentCount: anObject [

	fixedArgumentCount := anObject
]

{ #category : 'private' }
FFICalloutMethodBuilder >> generate [
	^ self generateMethodFromSpec: (self parseSignature: self signature)
]

{ #category : 'private' }
FFICalloutMethodBuilder >> generateFFICallout: builder spec: functionSpec ffiLibrary: ffiLibrary [

	"Builds a method call"
	"save ffi call as literal"
	builder pushLiteral: (self createFFICalloutLiteralFromSpec: functionSpec).
	"iterate arguments in order (in the function) to create the function call"
	functionSpec arguments do: [ :each | each emitResolvedTypeArgument: builder context: sender inCallout: self requestor ].
	"create the array"
	builder pushConsArray: functionSpec arguments size.
	"send call and store into result"
	builder send: #invokeWithArguments:.
	functionSpec arguments do: [ :each | each emitReturnArgument: builder context: sender ].
	"convert in case return type needs it. And return reseult"
	^ functionSpec returnType
		emitReturn: builder
		resultTempVar: #result
		context: sender
		inCallout: self requestor
]

{ #category : 'private' }
FFICalloutMethodBuilder >> generateMethodFromSpec: functionSpec [
	| ir ffiLibrary method |
	functionSpec resolveUsing: self requestor.

	ffiLibrary := self extractLibrary.

	ir := self irBuilderClass buildIR: [ :builder | | r properties |

		"Copy the properties of the old method"
		properties := sender compiledCode properties.
		properties
			ifNotNil: [ properties := properties copy.
				properties method: nil.
				builder properties: properties ].

		builder
			numArgs: self argumentNames size;
			addTemps: (self argumentNames copyWith: #result).

		ffiLibrary preMethodBuildContext: sender builder: builder spec: functionSpec.
		r := self generateFFICallout: builder spec: functionSpec ffiLibrary: ffiLibrary.
		ffiLibrary postMethodBuildContext: sender builder: builder spec: functionSpec.
		r].
	ir compilationContext compiledMethodClass: FFICompiledMethod.
	method := ir generate.
	(self method isCompiledMethod and: [ self method hasSourcePointer ])
		ifTrue: [ method sourcePointer: self method sourcePointer ].
	^method
]

{ #category : 'initialization' }
FFICalloutMethodBuilder >> initialize [
	super initialize.
	functionResolutionStrategies := FFIFunctionResolutionStrategy allSubclasses collect: [:aClass | aClass new].
	fixedArgumentCount := 0
]

{ #category : 'initialization' }
FFICalloutMethodBuilder >> initializeCalloutAPI: aCalloutAPI [
	calloutAPI := aCalloutAPI.
	self initialize
]

{ #category : 'private' }
FFICalloutMethodBuilder >> irBuilderClass [

	^ self class irBuilderClass
]

{ #category : 'accessing' }
FFICalloutMethodBuilder >> library [
	^ library
]

{ #category : 'accessing' }
FFICalloutMethodBuilder >> library: aLibrary [
	"A module can be a string with a path to the library or a reference to a class who is child
	 of FFILibrary.
	 Example: 'libc' or LibC"
	library := aLibrary
]

{ #category : 'accessing' }
FFICalloutMethodBuilder >> libraryName [
	"Answer the module name, who can come from a string with the path to the module or a
	 reference to a class who is child of FFILibrary"
	self library ifNil: [ ^ nil ].
	^ self library asFFILibrary libraryName
]

{ #category : 'accessing' }
FFICalloutMethodBuilder >> method [
	^ self sender homeMethod
]

{ #category : 'private' }
FFICalloutMethodBuilder >> parseSignature: aSignature [
	^ FFIFunctionParser new
		requestor: self requestor;
		parseNamedFunction: aSignature
]

{ #category : 'accessing' }
FFICalloutMethodBuilder >> requestor [
	^ requestor ifNil: [ requestor := self createFFICallout ]
]

{ #category : 'accessing' }
FFICalloutMethodBuilder >> requestor: anObject [
	"The object who made the request for FFI.
	 By default, NBFFICallout (check #requestor)"
	requestor := anObject
]

{ #category : 'accessing' }
FFICalloutMethodBuilder >> sender [
	^ sender
]

{ #category : 'accessing' }
FFICalloutMethodBuilder >> sender: anObject [
	sender := anObject
]

{ #category : 'accessing' }
FFICalloutMethodBuilder >> signature [
	^ signature
]

{ #category : 'accessing' }
FFICalloutMethodBuilder >> signature: anObject [
	signature := anObject
]
