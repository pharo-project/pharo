"
Tests that SycConvertTempToInstVarCommand can run when a temporary is selected in a method editor, but not an argument.
"
Class {
	#name : 'SycConvertTempToinstVarCommandTest',
	#superclass : 'TestCase',
	#category : 'SystemCommands-MethodCommands-Tests-Tests',
	#package : 'SystemCommands-MethodCommands-Tests',
	#tag : 'Tests'
}

{ #category : 'tests' }
SycConvertTempToinstVarCommandTest >> testCanExecuteOnArgumentNode [

	| argNode sourceCodeContext |
	argNode := OCVariableNode new variable: ArgumentVariable new.
	sourceCodeContext := SycMockSourceCodeContext selectedNode: argNode.
	self deny: (SycConvertTempToInstVarCommand new
			 context: sourceCodeContext;
			 yourself) canBeExecuted
]

{ #category : 'tests' }
SycConvertTempToinstVarCommandTest >> testCanExecuteOnTemporaryNode [

	| sourceCodeContext tempNode |
	tempNode := OCVariableNode new variable: TemporaryVariable new.
	sourceCodeContext := SycMockSourceCodeContext selectedNode: tempNode.
	self assert: (SycConvertTempToInstVarCommand new
			 context: sourceCodeContext;
			 yourself) canBeExecuted
]
