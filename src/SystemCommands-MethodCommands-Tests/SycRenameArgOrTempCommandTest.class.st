"
Tests that SycRenameArgOrTempCommand can run when a temporary or an argument is selected in a method editor.
"
Class {
	#name : 'SycRenameArgOrTempCommandTest',
	#superclass : 'TestCase',
	#category : 'SystemCommands-MethodCommands-Tests-Tests',
	#package : 'SystemCommands-MethodCommands-Tests',
	#tag : 'Tests'
}

{ #category : 'tests' }
SycRenameArgOrTempCommandTest >> testCanExecuteOnArgumentNode [

	| argNode sourceCodeContext |
	argNode := OCVariableNode new variable: ArgumentVariable new.
	sourceCodeContext := SycMockSourceCodeContext selectedNode: argNode.
	self assert: (SycRenameArgOrTempCommand new
			 context: sourceCodeContext;
			 yourself) canBeExecuted
]

{ #category : 'tests' }
SycRenameArgOrTempCommandTest >> testCanExecuteOnTemporaryNode [

	| sourceCodeContext tempNode |
	tempNode := OCVariableNode new variable: TemporaryVariable new.
	sourceCodeContext := SycMockSourceCodeContext selectedNode: tempNode.
	self assert: (SycRenameArgOrTempCommand new
			 context: sourceCodeContext;
			 yourself) canBeExecuted
]
