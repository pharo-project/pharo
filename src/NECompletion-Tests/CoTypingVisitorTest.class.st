"
Regression tests for CoTypingVisitor handling of literal ByteArrays (#[...]) and super/self nodes in DoIt, detached, and ProtoObject contexts.
"
Class {
	#name : 'CoTypingVisitorTest',
	#superclass : 'TestCase',
	#category : 'NECompletion-Tests',
	#package : 'NECompletion-Tests'
}

{ #category : 'tests' }
CoTypingVisitorTest >> testDoItAndProtoObjectSuperDoNotCrashOrStoreNilType [

	| doItAst protoAst |
	doItAst := OCParser parseExpression: '| x | x := super. [ x := ''ok'' ]'.
	CoTypingVisitor new visitNode: doItAst.
	self deny: (doItAst statements first value hasProperty: #type).

	protoAst := OCParser parseMethod: 'probe | x | x := super foo. [ x := 1 ]'.
	protoAst methodClass: ProtoObject.
	protoAst doSemanticAnalysis.
	CoTypingVisitor new visitNode: protoAst.
	self deny: (protoAst statements first value receiver hasProperty: #type)
]

{ #category : 'tests' }
CoTypingVisitorTest >> testLiteralByteArrayAndArrayAreTypedDistinctly [

	| ast byteVar arrayVar |
	ast := OCParser parseMethod: 'probe | bytes list | bytes := #[ 1 2 3 ]. list := #( 1 2 3 ). ^ bytes'.
	ast methodClass: Object.
	ast doSemanticAnalysis.
	CoTypingVisitor new visitNode: ast.
	byteVar := ast statements last value.
	arrayVar := ast statements second variable.
	self assert: (ast statements first value propertyAt: #type) equals: ByteArray.
	self assert: (ast statements second value propertyAt: #type) equals: Array.
	self assert: (byteVar propertyAt: #type) equals: ByteArray.
	self deny: (arrayVar hasProperty: #type)
]
