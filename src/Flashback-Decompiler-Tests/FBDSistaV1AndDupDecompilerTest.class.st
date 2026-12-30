"
Regression tests for SistaV1 bytecodes (pushActiveProcess, directedSuperSend:numArgs:, blockReturnConstant:, full closures with receiverOnStack) and doDup temporary numbering in FBIRBytecodeDecompiler and FBDDecompiler.
"
Class {
	#name : 'FBDSistaV1AndDupDecompilerTest',
	#superclass : 'TestCase',
	#category : 'Flashback-Decompiler-Tests-Base',
	#package : 'Flashback-Decompiler-Tests',
	#tag : 'Base'
}

{ #category : 'helpers' }
FBDSistaV1AndDupDecompilerTest >> buildDirectedSuperMethod [

	| generator method |
	generator := OCIRBytecodeGenerator newWithEncoderClass: EncoderForSistaV1.
	generator numArgs: 0.
	generator numTemps: 0.
	generator pushReceiver.
	generator inBlock: true.
	generator send: #key toSuperOf: Association.
	generator inBlock: false.
	generator returnTop.
	method := generator compiledMethod.
	method selector: #directedSuperProbe.
	method methodClass: Association.
	^ method
]

{ #category : 'tests' }
FBDSistaV1AndDupDecompilerTest >> testDirectedSuperSendDecompilesToIRAndAST [

	| method ir rebuiltMethod ast |
	method := self buildDirectedSuperMethod.
	ir := FBIRBytecodeDecompiler new decompile: method.
	rebuiltMethod := ir compiledMethod.
	rebuiltMethod methodClass: Association.
	self
		assert: (rebuiltMethod valueWithReceiver: (#alpha -> 1))
		equals: #alpha.
	ast := FBDDecompiler new decompile: method.
	self assert: ast statements first isReturn.
	self assert: ast statements first value isSuperSend.
	self assert: ast statements first value selector equals: #key
]

{ #category : 'tests' }
FBDSistaV1AndDupDecompilerTest >> testDoDupNumbersFirstGeneratedTemporaryFromOne [

	| method ast recompiled |
	method := (OCIRBuilder new
		           pushLiteral: 20;
		           send: #yourself;
		           pushDup;
		           send: #+;
		           returnTop;
		           ir) compiledMethod.
	method selector: #dupProbe.
	method methodClass: FBDExamples.
	ast := FBDDecompiler new decompile: method.
	self
		assertCollection: (ast temporaries collect: #name) asArray
		equals: #( 'tmp1' ).
	recompiled := FBDExamples compiler
		              source: ast formattedCode;
		              compile.
	self assert: (recompiled valueWithReceiver: FBDExamples new) equals: 40
]

{ #category : 'tests' }
FBDSistaV1AndDupDecompilerTest >> testFullClosureReceiverOnStackDecompilesToASTAndIR [

	| block method decompiledIR ast recompiled |
	block := (FBDExamples compiler
		          source: 'probe | t | t := 7. ^ [ { self. t } ]';
		          compile) literals detect: #isCompiledBlock.
	method := (OCIRBuilder new
		           addTemps: #( t );
		           pushLiteral: 7;
		           storeTemp: #t;
		           popTop;
		           pushLiteral: 40;
		           pushLiteral: 2;
		           send: #+;
		           pushFullClosureCompiledBlock: block
		           copiedValues: #( t )
		           outerContextNeeded: true
		           receiverOnStack: true;
		           returnTop;
		           ir) compiledMethod.
	method selector: #closureReceiverOnStackProbe.
	method methodClass: FBDExamples.
	decompiledIR := FBIRBytecodeDecompiler new decompile: method.
	self
		assert: (decompiledIR compiledMethod valueWithReceiver: FBDExamples new) value
		equals: #( 42 7 ).
	ast := FBDDecompiler new decompile: method.
	recompiled := FBDExamples compiler
		              source: ast formattedCode;
		              compile.
	self
		assert: (recompiled valueWithReceiver: FBDExamples new) value
		equals: #( 42 7 )
]

{ #category : 'tests' }
FBDSistaV1AndDupDecompilerTest >> testPushActiveProcessDecompilesToIRAndAST [

	| method decompiledIR ast recompiled |
	method := (OCIRBuilder new
		           pushThisProcess;
		           send: #class;
		           returnTop;
		           ir) compiledMethod.
	method selector: #activeProcessProbe.
	method methodClass: FBDExamples.
	decompiledIR := FBIRBytecodeDecompiler new decompile: method.
	self assert: decompiledIR compiledMethod symbolic equals: method symbolic.
	self
		assert: (decompiledIR compiledMethod valueWithReceiver: nil)
		equals: Process.
	ast := FBDDecompiler new decompile: method.
	recompiled := FBDExamples compiler
		              source: ast formattedCode;
		              compile.
	self
		assert: (recompiled valueWithReceiver: FBDExamples new)
		equals: Process
]
