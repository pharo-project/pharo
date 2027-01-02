"
Tests which variables a ClySourceCodeContext considers selected, from the selected node of the method editor.
"
Class {
	#name : 'ClySourceCodeContextTest',
	#superclass : 'TestCase',
	#category : 'Calypso-SystemTools-FullBrowser-Tests',
	#package : 'Calypso-SystemTools-FullBrowser-Tests'
}

{ #category : 'helpers' }
ClySourceCodeContextTest >> contextOnVariable: aVariable [
	"The context does not need its tool to answer about the selected node"

	^ ClySourceCodeContext for: nil selectedNode: (OCVariableNode new variable: aVariable)
]

{ #category : 'tests' }
ClySourceCodeContextTest >> testArgumentIsSelected [

	| context |
	context := self contextOnVariable: ArgumentVariable new.
	self assert: context isArgOrTempVariableSelected.
	self deny: context isTempVariableSelected
]

{ #category : 'tests' }
ClySourceCodeContextTest >> testNothingIsSelected [

	| context |
	context := ClySourceCodeContext for: nil selectedNode: nil.
	self deny: context isArgOrTempVariableSelected.
	self deny: context isTempVariableSelected
]

{ #category : 'tests' }
ClySourceCodeContextTest >> testTemporaryIsSelected [

	| context |
	context := self contextOnVariable: TemporaryVariable new.
	self assert: context isArgOrTempVariableSelected.
	self assert: context isTempVariableSelected
]
