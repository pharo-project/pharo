"
Tests for AST lifecycle in ClyMethodCodeEditorToolMorph when edits are cancelled or reverted.
"
Class {
	#name : 'ClyMethodCodeEditorToolMorphTest',
	#superclass : 'ClyBrowserContextAbstractTest',
	#category : 'Calypso-Browser-Tests',
	#package : 'Calypso-Browser-Tests'
}

{ #category : 'tests' }
ClyMethodCodeEditorToolMorphTest >> testCancelChangesRestoresCompiledMethodAST [

	| tool |
	tool := self findBrowserTool: ClyMethodCodeEditorToolMorph.
	tool waitBuildCompletion.
	self assert: tool selectedSourceNode methodNode compiledMethod equals: tool editingMethod.

	tool pendingText: tool editingText , ' '.
	tool textChanged: nil.
	self assert: tool hasUnacceptedEdits.
	self assert: tool selectedSourceNode methodNode compiledMethod isNil.

	tool cancelChanges.
	self deny: tool hasUnacceptedEdits.
	self assert: tool selectedSourceNode methodNode compiledMethod equals: tool editingMethod
]

{ #category : 'tests' }
ClyMethodCodeEditorToolMorphTest >> testTextChangedWhenNoUnacceptedEditsRestoresCompiledMethodAST [

	| tool |
	tool := self findBrowserTool: ClyMethodCodeEditorToolMorph.
	tool waitBuildCompletion.
	self assert: tool selectedSourceNode methodNode compiledMethod equals: tool editingMethod.

	tool pendingText: tool editingText , ' '.
	tool textChanged: nil.
	self assert: tool hasUnacceptedEdits.
	self assert: tool selectedSourceNode methodNode compiledMethod isNil.

	tool textMorph setText: tool editingText.
	tool textModel clearUserEdits.
	tool textChanged: nil.
	self deny: tool hasUnacceptedEdits.
	self assert: tool selectedSourceNode methodNode compiledMethod equals: tool editingMethod
]
