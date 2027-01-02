"
This class contains tests

Parametrized matrix test class to run various test on code snippets.
The only parameter is the instance variable `snippet` that is the current code snippet <OCCodeSnippet>.
"
Class {
	#name : 'OCCodeSnippetTest',
	#superclass : 'ParametrizedTestCase',
	#instVars : [
		'snippet'
	],
	#category : 'AST-Core-Tests-Snippets',
	#package : 'AST-Core-Tests',
	#tag : 'Snippets'
}

{ #category : 'building suites' }
OCCodeSnippetTest class >> testParameters [

	^ ParametrizedTestMatrix new
		  forSelector: #snippet addOptions: OCCodeSnippet allSnippets;
		  yourself
]

{ #category : 'helpers' }
OCCodeSnippetTest >> compileSnippet: anOCCodeSnippet [

	^ [
		  OpalCompiler new
			  permitFaulty: true;
			  isScripting: anOCCodeSnippet isScripting;
			  source: anOCCodeSnippet source;
			  compileOrFail ]
		  on: OCCompilationError
		  do: [ :e | "Compilation should success, because its the *faulty* mode"
				  anOCCodeSnippet ifSkip: #compile then: [ ^ nil ]. "If this is expected, then just return nil" "Otherwise, pass the error"
				  e pass ]
]

{ #category : 'running' }
OCCodeSnippetTest >> setUp [

	super setUp.
	self skipIf: testSelector asSymbol.
]

{ #category : 'asserting' }
OCCodeSnippetTest >> skipIf: aSymbol [

	snippet ifSkip: aSymbol then: [ self skip ]
]

{ #category : 'accessing' }
OCCodeSnippetTest >> snippet [

	^ snippet
]

{ #category : 'accessing' }
OCCodeSnippetTest >> snippet: anObject [

	snippet := anObject
]
