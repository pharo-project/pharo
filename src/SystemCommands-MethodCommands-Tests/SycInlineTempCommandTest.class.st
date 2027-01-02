"
Tests that SycInlineTempCommand can run when a temporary is selected in a method editor, but not an argument.
"
Class {
	#name : 'SycInlineTempCommandTest',
	#superclass : 'TestCase',
	#category : 'SystemCommands-MethodCommands-Tests-Tests',
	#package : 'SystemCommands-MethodCommands-Tests',
	#tag : 'Tests'
}

{ #category : 'tests' }
SycInlineTempCommandTest >> testCanExecuteOnArgumentNode [

	| argNode sourceCodeContext |
	argNode := OCVariableNode new variable: ArgumentVariable new.
	sourceCodeContext := SycMockSourceCodeContext selectedNode: argNode.
	self deny: (SycInlineTempCommand new
			 context: sourceCodeContext;
			 yourself) canBeExecuted
]

{ #category : 'tests' }
SycInlineTempCommandTest >> testCanExecuteOnTemporaryNode [

	| sourceCodeContext tempNode |
	tempNode := OCVariableNode new variable: TemporaryVariable new.
	sourceCodeContext := SycMockSourceCodeContext selectedNode: tempNode.
	self assert: (SycInlineTempCommand new
			 context: sourceCodeContext;
			 yourself) canBeExecuted
]
