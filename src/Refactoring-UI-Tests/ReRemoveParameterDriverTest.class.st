"
I test ReRemoveParameterDriver. I verify that the driver gathers the modified signature, validates it and runs RBRemoveParameterRefactoring.
"
Class {
	#name : 'ReRemoveParameterDriverTest',
	#superclass : 'ReDriverTest',
	#category : 'Refactoring-UI-Tests',
	#package : 'Refactoring-UI-Tests'
}

{ #category : 'tests' }
ReRemoveParameterDriverTest >> testRemoveParameterExpectSuccess [

	| rbclasses model method driver dialog methodName |
	rbclasses := RBClassEnvironment classes: { ReExampleWithMessages }.
	model := RBNamespace onEnvironment: rbclasses.
	method := (model classObjectFor: ReExampleWithMessages) methodFor: 'renameThisMethod:' asSymbol.
	driver := ReRemoveParameterDriver new
		          scopes: { rbclasses }
		          model: model
		          removeParameterFromMethodSignature: method
		          in: ReExampleWithMessages.
	self setUpDriver: driver.
	methodName := RBMethodName selector: #renameThisMethod arguments: #(  ).
	dialog := MockObject new.
	dialog on: #cancelled respond: false.
	dialog on: #methodName respond: methodName.
	driver requestDialog: dialog.
	driver runRefactoring.
	self assert: driver refactoring model changes changes size equals: 4
]
