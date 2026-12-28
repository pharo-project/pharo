Class {
	#name : 'LazyClassVariableTest',
	#superclass : 'SlotSilentTest',
	#category : 'VariablesLibrary-Tests-Tests',
	#package : 'VariablesLibrary-Tests',
	#tag : 'Tests'
}

{ #category : 'tests' }
LazyClassVariableTest >> testLazyClassVarCompiled [
	| classVar |
	<ignoreNotImplementedSelectors: #(ClassVar ClassVar:)>
	classVar := #ClassVar => LazyClassVariable default: 5.
	aClass := self make: [ :builder | builder sharedVariables: {classVar}].

	self compileAccessorsFor: classVar.
	self assert: aClass new ClassVar equals: 5.
	aClass new ClassVar: 6.
	self assert: aClass new ClassVar equals: 6
]

{ #category : 'tests' }
LazyClassVariableTest >> testLazyClassVarReadReflective [
	| classVar |
	classVar := #ClassVar => LazyClassVariable default: 5.
	aClass := self make: [ :builder | builder sharedVariables: {classVar}].

	self assert: classVar read equals: 5.
	classVar write: 10.
	self assert: classVar read equals: 10
]

{ #category : 'tests' }
LazyClassVariableTest >> testLazyClassVarReadReflectiveBlock [
	| classVar |
	classVar := #ClassVar => LazyClassVariable default: [5].
	aClass := self make: [ :builder | builder sharedVariables: {classVar}].

	self assert: classVar read equals: 5.
	classVar write: 10.
	self assert: classVar read equals: 10
]

{ #category : 'tests' }
LazyClassVariableTest >> testLazyClassVariableDefinitionString [
	| classVariable |
	classVariable := #myClassVar => LazyClassVariable default: 5 .
	self assert: classVariable definitionString equals: '#myClassVar => LazyClassVariable default: 5'.
	classVariable := #myClassVar => LazyClassVariable default: [ 5 ].
	self assert: classVariable definitionString equals: '#myClassVar => LazyClassVariable default: [ 5 ]'.
	"if the default is really a block"
	classVariable := #myClassVar => LazyClassVariable default: [ 5 ].
	self assert: classVariable definitionString equals: '#myClassVar => LazyClassVariable default: [ 5 ]'
]

{ #category : 'tests' }
LazyClassVariableTest >> testLazyClassVariableThatWasNotReadGetsItsNewDefaultWhenTheClassChanges [

	aClass := self make: [ :builder |
		          builder sharedVariables: {
			          (#Read => LazyClassVariable default: 5).
			          (#NotRead => LazyClassVariable default: 5) } ].
	self assert: (aClass readClassVariableNamed: #Read) equals: 5.

	aClass := self make: [ :builder |
		          builder sharedVariables: {
			          (#Read => LazyClassVariable default: 6).
			          (#NotRead => LazyClassVariable default: 6) } ].

	self assert: (aClass readClassVariableNamed: #Read) equals: 5.
	self assert: (aClass readClassVariableNamed: #NotRead) equals: 6
]

{ #category : 'tests' }
LazyClassVariableTest >> testNewDefaultThatIsEqualToTheOldOneIsKept [
	"1 = 1.0, but the methods use the new default"

	aClass := self make: [ :builder | builder sharedVariables: { (#ClassVar => LazyClassVariable default: 1) } ].
	aClass := self class classInstaller update: aClass to: [ :builder |
		          builder
			          slots: #( added );
			          sharedVariables: { (#ClassVar => LazyClassVariable default: 1.0) } ].

	self assert: (aClass classVariableNamed: #ClassVar) default class identicalTo: 1.0 class
]
