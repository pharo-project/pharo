Class {
	#name : 'OCASTSemanticAnalyzerTest',
	#superclass : 'TestCase',
	#category : 'OpalCompiler-Tests-Semantic',
	#package : 'OpalCompiler-Tests',
	#tag : 'Semantic'
}

{ #category : 'tests' }
OCASTSemanticAnalyzerTest >> testFaultyMethodArgumentDefiningNode [
	| ast argNode |
	ast := OCParser parseFaultyMethod: 'baseline: of:spec ^ spec'.
	ast doSemanticAnalysis.
	self assert: ast arguments first isParseError.
	self assert: ast arguments first variable isNil.
	argNode := ast arguments second.
	self assert: argNode variable definingNode equals: argNode.
	self assert: argNode isDefinition
]

{ #category : 'tests' }
OCASTSemanticAnalyzerTest >> testWhileWithArg [
	"If we analyse #whileTrue with a block that has an argument, answer false for #isInlineWhile.
	executing this code would lead to a runtime error, which is what we expect"
	| ast |
	ast := OCParser parseExpression: '[:test | ] whileTrue'.
	self deny: ast sendNodes first isInlineWhile
]
