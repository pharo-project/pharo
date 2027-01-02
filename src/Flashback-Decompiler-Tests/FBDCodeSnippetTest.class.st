"
I decompile the code snippets of the compiler.
"
Class {
	#name : 'FBDCodeSnippetTest',
	#superclass : 'OCCodeSnippetTest',
	#category : 'Flashback-Decompiler-Tests-Base',
	#package : 'Flashback-Decompiler-Tests',
	#tag : 'Base'
}

{ #category : 'tests' }
FBDCodeSnippetTest >> testDecompileIR [

	| method ir |
	method := self compileSnippet: snippet.
	method ifNil: [ ^ self skip ]. "Another test responsibility"
	ir := method decompileIR.
	self assert: ir class equals: OCIRMethod.
	"Decompilation lose information. Not sure how to test more"
]
