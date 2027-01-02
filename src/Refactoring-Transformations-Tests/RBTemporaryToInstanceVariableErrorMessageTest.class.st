"
Regression test verifying that RBTemporaryToInstanceVariableTransformation formats the missing-parse-tree error message with the target class name instead of 'ByteString'.
"
Class {
	#name : 'RBTemporaryToInstanceVariableErrorMessageTest',
	#superclass : 'TestCase',
	#category : 'Refactoring-Transformations-Tests-Test',
	#package : 'Refactoring-Transformations-Tests',
	#tag : 'Test'
}

{ #category : 'tests' }
RBTemporaryToInstanceVariableErrorMessageTest >> testMissingParseTreeErrorMessageIncludesClassName [

	| model targetClass transformation messageText |
	model := RBNamespace onEnvironment: (RBClassEnvironment classes: #(  )).
	model defineClass: [ :builder |
		builder
			superclassName: #Object;
			name: #SampleTempToInstVarTarget;
			package: #'Refactoring-Transformations-Tests' ].
	targetClass := model classNamed: #SampleTempToInstVarTarget.
	transformation := RBTemporaryToInstanceVariableTransformation
		                  model: model
		                  class: targetClass
		                  selector: #nonExistentSelector
		                  variable: 'tempVar'.
	messageText := nil.
	[ transformation isTemporaryVariableNameValid ]
		on: RBRefactoringError
		do: [ :err | messageText := err messageText ].
	self
		assert: messageText
		equals: 'Could not create parse tree for SampleTempToInstVarTarget>>nonExistentSelector'
]
