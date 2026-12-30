Class {
	#name : 'PharoChangesCondenserTest',
	#superclass : 'TestCase',
	#instVars : [
		'condenser',
		'original',
		'ffiMethod'
	],
	#category : 'System-SourcesCondenser-Tests',
	#package : 'System-SourcesCondenser-Tests'
}

{ #category : 'helpers' }
PharoChangesCondenserTest >> compiledMethod [

	^ Object compiler
		  source: self methodSource;
		  compileOrFail
]

{ #category : 'helpers' }
PharoChangesCondenserTest >> methodSource [

	^ 'answer ^ 42'
]

{ #category : 'running' }
PharoChangesCondenserTest >> setUp [

	super setUp.
	condenser := PharoChangesCondenser new.
	condenser stream: (WriteStream on: String new).
	original := self compiledMethod.
	ffiMethod := self compiledMethod.
	ffiMethod propertyAt: #ffiNonCompiledMethod put: original
]

{ #category : 'tests' }
PharoChangesCondenserTest >> testSwapSourcePointerOfFFIMethodUpdatesItsOriginal [
	"The FFI method was called before its source was written"

	| expected |
	expected := self writtenSourcePointerOf: ffiMethod.
	condenser swapSourcePointerOfMethod: ffiMethod.

	self assert: ffiMethod sourcePointer equals: expected.
	self assert: original sourcePointer equals: expected
]

{ #category : 'tests' }
PharoChangesCondenserTest >> testSwapSourcePointerOfMethod [

	| expected |
	expected := self writtenSourcePointerOf: original.
	condenser swapSourcePointerOfMethod: original.

	self assert: original sourcePointer equals: expected
]

{ #category : 'tests' }
PharoChangesCondenserTest >> testSwapSourcePointerOfMethodReplacedByFFIMethodOnceWritten [
	"The FFI method was called after the source of the original was written"

	| expected |
	expected := self writtenSourcePointerOf: original.
	condenser swapSourcePointerOfMethod: ffiMethod.

	self assert: ffiMethod sourcePointer equals: expected.
	self assert: original sourcePointer equals: expected
]

{ #category : 'helpers' }
PharoChangesCondenserTest >> writtenSourcePointerOf: aMethod [
	"Write the source of aMethod and answer the source pointer it should get"

	^ condenser sourcePointerFor: (condenser writeRemoteString: self methodSource for: aMethod)
]
