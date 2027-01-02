"
I format the code snippets of the compiler, and compare them with the format that each snippet expects.
"
Class {
	#name : 'EFCodeSnippetTest',
	#superclass : 'OCCodeSnippetTest',
	#category : 'EnlumineurFormatter-Tests',
	#package : 'EnlumineurFormatter-Tests'
}

{ #category : 'tests' }
EFCodeSnippetTest >> testFormattedCode [

	| ast |
	ast := snippet parse.
	self assert: (EFFormatter format: ast) withSeparatorsCompacted equals: snippet formattedCode withSeparatorsCompacted
]
