Class {
	#name : 'OCBytecodeGeneratorTest',
	#superclass : 'TestCase',
	#category : 'OpalCompiler-Tests-Bytecode',
	#package : 'OpalCompiler-Tests',
	#tag : 'Bytecode'
}

{ #category : 'accessing' }
OCBytecodeGeneratorTest class >> packageNamesUnderTest [
	^ #('OpalCompiler')
]

{ #category : 'helpers' }
OCBytecodeGeneratorTest >> bytecodeGenerator [

	^ (OCIRBytecodeGenerator newWithEncoderClass: EncoderForSistaV1)
		  compilationContext: OCCompilationContext new;
		  yourself
]

{ #category : 'tests - execution' }
OCBytecodeGeneratorTest >> testExample [
	| cm |
	cm := self bytecodeGenerator
		numArgs: 1;
		numTemps: 1;
		pushTemp: 1;
		pushInstVar: 2;
		send: #>;
		if: false goto: #else;
		pushLiteral: 'yes';
		returnTop;
		label: #else;
		pushLiteral: 'no';
		returnTop;
		compiledMethod.
	cm methodClass: self class.
	cm selector: #test.

	self assert: (cm isKindOf: CompiledMethod).
	self assert: (cm valueWithReceiver: 2 @ 2 arguments: #(1)) equals: 'no'.
	self assert: (cm valueWithReceiver: 2 @ 2 arguments: #(3)) equals: 'yes'.
	^ cm
]

{ #category : 'tests - execution' }
OCBytecodeGeneratorTest >> testExample2 [
	| cm |
	cm := self bytecodeGenerator
		numArgs: 1;
		numTemps: 1;
		pushInstVar: 2;
		pushTemp: 1;
		send: #<;
		if: false goto: #else;
		pushLiteral: 'yes';
		returnTop;
		label: #else;
		pushLiteral: 'no';
		returnTop;
		compiledMethod.

	self assert: (cm isKindOf: CompiledMethod).
	self assert: (cm valueWithReceiver: 2 @ 2 arguments: #(1)) equals: 'no'.
	self assert: (cm valueWithReceiver: 2 @ 2 arguments: #(3)) equals: 'yes'.
	^ cm
]

{ #category : 'tests - execution' }
OCBytecodeGeneratorTest >> testSistaV1RefersInBytecodeToCharacterAndNilLiterals [
	| asciiMethod wideMethod maxBmpMethod nilReturnMethod |
	asciiMethod := self bytecodeGenerator
		numArgs: 0;
		numTemps: 0;
		pushLiteral: $a;
		returnTop;
		compiledMethod.
	self assert: (asciiMethod hasLiteral: $a).
	self deny: (asciiMethod hasLiteral: $b).
	self deny: (asciiMethod hasLiteral: (Character value: 16r0361)).

	wideMethod := self bytecodeGenerator
		numArgs: 0;
		numTemps: 0;
		pushLiteral: (Character value: 16r0361);
		returnTop;
		compiledMethod.
	self assert: (wideMethod hasLiteral: (Character value: 16r0361)).
	self deny: (wideMethod hasLiteral: $a).
	self deny: (wideMethod hasLiteral: (Character value: 16r1F600)).

	maxBmpMethod := self bytecodeGenerator
		numArgs: 0;
		numTemps: 0;
		pushLiteral: (Character value: 16rFFFF);
		returnTop;
		compiledMethod.
	self assert: (maxBmpMethod hasLiteral: (Character value: 16rFFFF)).

	nilReturnMethod := ((OpalCompiler new compile: 'm ^ [ ]') literals
		detect: [ :lit | lit isEmbeddedBlock ]) compiledBlock.
	self assert: (EncoderForSistaV1
		method: nilReturnMethod
		refersInBytecodeToLiteral: nil
		specialSelectorIndex: nil)
]
