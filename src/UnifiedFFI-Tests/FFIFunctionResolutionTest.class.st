Class {
	#name : 'FFIFunctionResolutionTest',
	#superclass : 'FFIAbstractTest',
	#instVars : [
		'stack'
	],
	#category : 'UnifiedFFI-Tests-Tests',
	#package : 'UnifiedFFI-Tests',
	#tag : 'Tests'
}

{ #category : 'helpers' }
FFIFunctionResolutionTest >> pushInstVar: anInteger [

	stack push: {#ivar . anInteger}
]

{ #category : 'helpers' }
FFIFunctionResolutionTest >> pushLiteral: aLiteral [

	stack push: { #literal . aLiteral }
]

{ #category : 'helpers' }
FFIFunctionResolutionTest >> pushLiteralVariable: aClassVariable [

	stack push: { #classVariable . aClassVariable }
]

{ #category : 'helpers' }
FFIFunctionResolutionTest >> pushReceiver [

	stack push: #( self )
]

{ #category : 'helpers' }
FFIFunctionResolutionTest >> pushTemp: aString [

	stack push: { #temp . aString }
]

{ #category : 'running' }
FFIFunctionResolutionTest >> setUp [

	super setUp.
	stack := Stack new
]

{ #category : 'tests' }
FFIFunctionResolutionTest >> testResolveArgumentVariableShouldSetArgumentVariableLoader [

	| argument receiver context resolver |
	argument := FFIVariableArgument
		name: 'arg'
		typeName: 'int'
		arity: 0.

	receiver := 17@25.
	context := Context
		sender: nil
		receiver: receiver
		method: Point>>#*
		arguments: #().
	resolver := FFICallout new
		sender: context;
		yourself.

	argument resolveUsing: resolver.
	argument loader emitArgument: self context: context.

	self assert: stack pop equals: { #temp . #arg }
]

{ #category : 'tests' }
FFIFunctionResolutionTest >> testResolveArgumentVariableWithExplicitTypeResolvesType [

	| argument receiver context resolver |
	argument := FFIVariableArgument
		name: 'arg'
		typeName: 'int'
		arity: 0.

	receiver := 17@25.
	context := Context
		sender: nil
		receiver: receiver
		method: Point>>#*
		arguments: #().

	resolver := FFICallout new
		sender: context;
		requestor: self;
		yourself.

	argument resolveUsing: resolver.

	self assert: argument resolvedType class equals: intType
]

{ #category : 'tests' }
FFIFunctionResolutionTest >> testResolveClassVariableShouldBeInt32Type [

	| argument receiver context resolver |
	argument := FFIVariableArgument
		name: 'AsciiOrder'
		typeName: 'int'
		arity: 0.

	receiver := 'aString'.
	context := Context
		sender: nil
		receiver: receiver
		method: String>>#asDuration
		arguments: #().
	resolver := FFICallout new
		sender: context;
		yourself.

	argument resolveUsing: resolver.

	self assert: argument resolvedType class equals: int32Type
]

{ #category : 'tests' }
FFIFunctionResolutionTest >> testResolveClassVariableShouldSetClassVariableLoader [

	| argument receiver context resolver |
	argument := FFIVariableArgument
		name: 'AsciiOrder'
		typeName: 'int'
		arity: 0.

	receiver := 'aString'.
	context := Context
		sender: nil
		receiver: receiver
		method: String>>#asDuration
		arguments: #().
	resolver := FFICallout new
		sender: context;
		yourself.

	argument resolveUsing: resolver.
	argument loader emitArgument: self context: context.

	self assert: stack pop equals: { #classVariable . (String classVariableNamed: #AsciiOrder )}.
	self assert: argument resolvedType class equals: int32Type
]

{ #category : 'tests' }
FFIFunctionResolutionTest >> testResolveConstantFalseShouldBeInt32Type [

	| argument resolver |
	argument := FFIConstantArgument new
		value: false;
		yourself.

	resolver := FFICallout new
		requestor: self;
		yourself.

	argument resolveUsing: resolver.

	self assert: argument resolvedType class equals: int32Type
]

{ #category : 'tests' }
FFIFunctionResolutionTest >> testResolveConstantFalseShouldSetConstantZeroLoader [

	| argument |
	argument := FFIConstantArgument new
		value: false;
		yourself.

	argument resolveUsing: FFICallout new.
	argument emitArgument: self context: nil inCallout: nil.

	self assert: stack pop equals: { #literal . 0 }
]

{ #category : 'tests' }
FFIFunctionResolutionTest >> testResolveConstantIntegerShouldBeInt32 [

	| argument |
	argument := FFIConstantArgument new
		value: 1;
		yourself.

	argument resolveUsing: FFICallout new.

	self assert: argument resolvedType class equals: uint32Type
]

{ #category : 'tests' }
FFIFunctionResolutionTest >> testResolveConstantIntegerShouldSetConstantLoader [

	| argument |
	argument := FFIConstantArgument new
		value: 1;
		yourself.

	argument resolveUsing: FFICallout new.
	argument  emitResolvedTypeArgument: self context: nil inCallout: nil.

	self assert: stack pop equals: { #literal . 1}
]

{ #category : 'tests' }
FFIFunctionResolutionTest >> testResolveConstantNULLShouldBeVoidPointerType [

	| argument |
	argument := FFIConstantArgument new
		value: 'NULL';
		yourself.

	argument resolveUsing: FFICallout new.

	self assert: argument resolvedType class equals: voidType.
	self assert: argument resolvedType pointerArity equals: 1
]

{ #category : 'tests' }
FFIFunctionResolutionTest >> testResolveConstantNULLShouldSetConstantNullLoader [

	| argument |
	argument := FFIConstantArgument new
		value: 'NULL';
		yourself.

	argument resolveUsing: FFICallout new.
	argument emitArgument: self context: nil inCallout: nil.

	self assert: stack pop equals: { #literal . ExternalAddress null}
]

{ #category : 'tests' }
FFIFunctionResolutionTest >> testResolveConstantNilShouldBeVoidPointerType [

	| argument |
	argument := FFIConstantArgument new
		value: nil;
		yourself.

	argument resolveUsing: FFICallout new.

	self assert: argument resolvedType class equals: voidType.
	self assert: argument resolvedType pointerArity equals: 1
]

{ #category : 'tests' }
FFIFunctionResolutionTest >> testResolveConstantNilShouldSetConstantNullLoader [

	| argument |
	argument := FFIConstantArgument new
		value: nil;
		yourself.

	argument resolveUsing: FFICallout new.
	argument emitArgument: self context: nil inCallout: nil.

	self assert: stack pop equals: { #literal . ExternalAddress null }
]

{ #category : 'tests' }
FFIFunctionResolutionTest >> testResolveConstantSelfOfExternalObjectShouldSetConstantFirstInstanceVariableLoader [

	| argument receiver context resolver |
	argument := FFIConstantArgument new
		value: #self;
		yourself.

	receiver := FFIExternalObjectForTest new.
	context := Context
		sender: nil
		receiver: receiver
		method: FFIExternalObjectForTest>>#testMethod
		arguments: #().

	resolver := FFICallout new
		sender: context;
		yourself.

	argument resolveUsing: resolver.
	argument loader emitArgument: self context: context inCallout: nil.

	self assert: stack pop equals: #(#ivar 1)
]

{ #category : 'tests' }
FFIFunctionResolutionTest >> testResolveConstantSelfShouldResolveToExternalObjectType [

	| argument receiver context resolver |
	argument := FFIConstantArgument new
		value: #self;
		yourself.

	receiver := FFIExternalObjectForTest new.
	context := Context
		sender: nil
		receiver: receiver
		method: FFIExternalObjectForTest>>#testMethod
		arguments: #().

	resolver := FFICallout new
		sender: context;
		yourself.

	argument resolveUsing: resolver.

	self assert: argument resolvedType equals: (receiver class asExternalTypeOn: nil)
]

{ #category : 'tests' }
FFIFunctionResolutionTest >> testResolveConstantSelfStringInStrictResolverFails [

	| argument resolver |
	argument := FFIConstantArgument new
		value: 17;
		yourself.

	resolver := FFICallout new.
	resolver beStrict.
	self should: [argument resolveUsing: resolver] raise: FFIUnsupportedUntypedLiteral
]

{ #category : 'tests' }
FFIFunctionResolutionTest >> testResolveConstantSelfStringShouldSetConstantLoader [

	| argument callout |
	argument := FFIConstantArgument new
		value: 'self';
		type: (FFITypeDeclaration typeName: 'char' arity: 1);
		yourself.

	callout := FFICallout new.

	argument resolveUsing: callout.
	argument emitArgument: self context: nil inCallout: callout.

	self assert: stack pop equals: { #literal . 'self' }
]

{ #category : 'tests' }
FFIFunctionResolutionTest >> testResolveConstantTrueShouldBeInt32Type [

	| argument resolver |
	argument := FFIConstantArgument new
		value: true;
		yourself.

	resolver := FFICallout new
		requestor: self;
		yourself.

	argument resolveUsing: resolver.

	self assert: argument resolvedType class equals: int32Type
]

{ #category : 'tests' }
FFIFunctionResolutionTest >> testResolveConstantTrueShouldSetConstantOneLoader [

	| argument |
	argument := FFIConstantArgument new
		value: true;
		yourself.

	argument resolveUsing: FFICallout new.
	argument emitArgument: self context: nil inCallout: nil.

	self assert: stack pop equals: { #literal . 1 }
]

{ #category : 'tests' }
FFIFunctionResolutionTest >> testResolveInstanceVariableShouldSetInstanceVariableLoader [

	| argument receiver context resolver |
	argument := FFIVariableArgument
		name: 'x'
		typeName: 'int'
		arity: 0.

	receiver := 17@25.
	context := Context
		sender: nil
		receiver: receiver
		method: Point>>#abs
		arguments: #().
	resolver := FFICallout new
		sender: context;
		yourself.

	argument resolveUsing: resolver.
	argument loader emitArgument: self context: context.

	self assert: stack pop equals: #(ivar 1)
]

{ #category : 'helpers' }
FFIFunctionResolutionTest >> ffiIndirectRegisteredCallback: anInteger [
	^ self
		ffiCall: #(int registeredCallback(int anInteger))
		module: TFTestLibraryUsingSameThreadRunner
		options: #(+optIndirectCall)
]

{ #category : 'helpers' }
FFIFunctionResolutionTest >> ffiRegisterCallback: aPointer [
	^ self
		ffiCall: #(void registerCallback(void *aPointer))
		module: TFTestLibraryUsingSameThreadRunner
]

{ #category : 'tests' }
FFIFunctionResolutionTest >> testResolveIndirectFunction [
	| library target function |
	OSPlatform current isWindows ifTrue: [ ^ self skip ].
	library := TFTestLibraryUsingSameThreadRunner uniqueInstance libraryName.
	target := ExternalAddress loadSymbol: 'id_int' module: library.
	self ffiRegisterCallback: target.

	function := TFExternalFunction
		name: 'registeredCallback'
		moduleName: library
		parameterTypes: #()
		returnType: TFBasicType void.
	FFIIndirectFunctionResolution new resolve: function.
	self assert: function address equals: target.

	self assert: (self ffiIndirectRegisteredCallback: 7) equals: 7.
	target := ExternalAddress loadSymbol: 'returnAnswer' module: library.
	self ffiRegisterCallback: target.
	self assert: (self ffiIndirectRegisteredCallback: 7) equals: 42
]
