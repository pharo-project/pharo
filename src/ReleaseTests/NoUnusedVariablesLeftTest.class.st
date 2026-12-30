"
Test to check if there are methods who have unused temporary variables in the image
"
Class {
	#name : 'NoUnusedVariablesLeftTest',
	#superclass : 'TestCase',
	#category : 'ReleaseTests-CleanCode',
	#package : 'ReleaseTests',
	#tag : 'CleanCode'
}

{ #category : 'accessing' }
NoUnusedVariablesLeftTest class >> defaultTimeLimit [

	^ 2 minute
]

{ #category : 'private' }
NoUnusedVariablesLeftTest >> methodHasUnusedTemporaryVariable: aCompiledMethod [

	(aCompiledMethod hasTemporaries or: [
		 aCompiledMethod sourceCode includes: $| ]) ifFalse: [ ^ false ].
	^ aCompiledMethod ast allSequenceNodes anySatisfy: [ :sequence |
		  sequence temporaries anySatisfy: [ :temp | temp binding isUsed not ] ]
]

{ #category : 'tests' }
NoUnusedVariablesLeftTest >> testNoUnusedClassVariablesLeft [

	| variables classes |
	variables := Smalltalk globals allClassesAndTraits flatCollect: [ :class | class classVariables ].

	variables := variables reject: [ :variable |
		             variable isReferenced or: [
			             variable definingClass pragmas anySatisfy: [ :pragma |
				             pragma selector = #ignoreUnusedClassVariables: and: [ (pragma argumentAt: 1) includes: variable name ] ] ] ].

	classes := variables collect: [ :each | each definingClass ] as: Set.

	self assert: classes isEmpty description: 'the following classes have unused class variables and should be cleaned: ' , classes asOrderedCollection asString
]

{ #category : 'tests' }
NoUnusedVariablesLeftTest >> testNoUnusedInstanceVariablesLeft [

	| variables classes |
	variables := Smalltalk globals allBehaviors flatCollect: [ :class | class instanceVariables ].

	variables := variables reject: [ :variable |
		             variable isReferenced or: [
			             variable definingClass pragmas anySatisfy: [ :pragma |
				             pragma selector = #ignoreUnusedVariables: and: [ (pragma argumentAt: 1) includes: variable name ] ] ] ].

	classes := variables collect: [ :each | each definingClass ] as: Set.

	self assert: classes isEmpty description: 'the following classes have unused instance variables and should be cleaned: ' , classes asOrderedCollection asString
]

{ #category : 'tests' }
NoUnusedVariablesLeftTest >> testNoUnusedTemporaryVariablesLeft [
	"Fail if there are methods who have unused temporary variables, in the method or in one of its blocks"
	| found validExceptions |
	found := SystemNavigation default allMethodsSelect: [ :m |
		         self methodHasUnusedTemporaryVariable: m ].

	"No other exceptions beside the ones mentioned here should be allowed"
	validExceptions := { MFClassA>>#method. MFClassB>>#method3. MFClassB>>#method2. TemporaryVariableTest>>#testIsReferenced }.
	"These tests and examples check how the compiler and the debugger handle unused temporaries of blocks"
	validExceptions := validExceptions , {
		DebugInfoTest>>#testBlockTemporaryVariableIsNotArgument.
		DebugInfoTest>>#testDoNotListVariablesDefinedInFollowingNonSurroundingLexicalScopes.
		DebugInfoTest>>#testDoNotListVariablesDefinedInPreviousNonSurroundingLexicalScopes.
		MethodMapExamples>>#exampleTempNamedPutTempVector.
		MethodMapExamples>>#exampleTempNamedPutTempVector2.
		MethodMapExamples>>#exampleTempNamedTempVector.
		MethodMapExamples>>#exampleTempNamedTempVector2.
		MethodMapTest>>#testBlockWithTempsSourceNode.
		OCClosureCompilerTest>>#testInlineBlockShadowVariableParameterAndVariable.
		OCClosureCompilerTest>>#testInlineBlockShadowVariableTemporary }.
	found removeAll: validExceptions.

	self assert: found isEmpty description: ('the following methods have unused temporary variables and should be cleaned: ', found asString)
]

{ #category : 'tests' }
NoUnusedVariablesLeftTest >> testUnusedTemporaryDetectionCoversConstantAndInlinedBlocks [

	| constantBlockMethod inlinedBlockMethod cleanMethod |
	constantBlockMethod := self class compiler
		                       source: 'probeConstant ^ [ | unusedTemp | 42 ]';
		                       compile.
	inlinedBlockMethod := self class compiler
		                      source: 'probeInlined ^ true ifTrue: [ | unusedInlined | 42 ]';
		                      compile.
	cleanMethod := self class compiler
		               source: 'probeUsed ^ true ifTrue: [ | usedTemp | usedTemp := 42. usedTemp ]';
		               compile.
	self assert: (self methodHasUnusedTemporaryVariable: constantBlockMethod).
	self assert: (self methodHasUnusedTemporaryVariable: inlinedBlockMethod).
	self deny: (self methodHasUnusedTemporaryVariable: cleanMethod)
]
