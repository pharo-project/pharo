Class {
	#name : 'ReRenameMethodDriverTest',
	#superclass : 'ReDriverTest',
	#category : 'Refactoring-UI-Tests',
	#package : 'Refactoring-UI-Tests'
}

{ #category : 'tests' }
ReRenameMethodDriverTest >> setUpMocksOn: driver [

	| requestClass dialog |
	dialog := MockObject new.
	dialog on: #cancelled respond: false.
	dialog on: #methodName respond: (RBMethodName selector: '2a' asSymbol arguments: #(  )).
	dialog on: #cancelled respond: false.
	dialog on: #methodName respond: (RBMethodName selector: #testName arguments: #(  )).
	driver requestDialog: dialog.
	requestClass := MockObject new.
	requestClass
		on: #openOn:withInvalidArgs:canRenameArgs:canRemoveArgs:canAddArgs:canEditName: respond: dialog;
		on: #openOn:withInvalidArgs:canRenameArgs:canRemoveArgs:canAddArgs:canEditName: respond: dialog.
	driver methodNameEditorPresenterClass: requestClass
]

{ #category : 'tests' }
ReRenameMethodDriverTest >> testInvalidNameFollowedByAValidNameExpectSuccess [

	| rbclasses driver model method |
	rbclasses := RBClassEnvironment classes: { ReExampleRoot }.
	model := RBNamespace onEnvironment: rbclasses.
	method := (model classObjectFor: ReExampleRoot) methodFor: 'accessingSharedVariable' asSymbol.
	driver := ReRenameMethodDriver new
		          scopes: { rbclasses }
		          model: model
		          renameMethodSignature: method
		          in: ReExampleRoot.
		
	self setUpDriver: driver.
	
	self setUpMocksOn: driver.
	
	driver runRefactoring.
	self assert: driver refactoring model changes changes size equals: 2.
	self assert: (driver refactoring model changes changes allSatisfy: [ :change | change changeClassName = #ReExampleRoot ])
]

{ #category : 'tests' }
ReRenameMethodDriverTest >> testValidNameExpectSuccess [

	| rbclasses driver model method dialog requestClass |
	rbclasses := RBClassEnvironment classes: { ReExampleRoot }.
	model := RBNamespace onEnvironment: rbclasses.
	method := (model classObjectFor: ReExampleRoot) methodFor: 'accessingSharedVariable' asSymbol.
	driver := ReRenameMethodDriver new
		          scopes: { rbclasses }
		          model: model
		          renameMethodSignature: method
		          in: ReExampleRoot.

	self setUpDriver: driver.

	dialog := MockObject new.
	dialog on: #cancelled respond: false.
	dialog on: #methodName respond: (RBMethodName selector: #newName arguments: #(  )).
	driver requestDialog: dialog.
	requestClass := MockObject new.
	requestClass on: #openOn:withInvalidArgs:canRenameArgs:canRemoveArgs:canAddArgs:canEditName: respond: dialog.
	driver methodNameEditorPresenterClass: requestClass.

	driver runRefactoring.

	self assert: driver refactoring model changes changes size equals: 2.
	self assert: (driver refactoring model changes changes allSatisfy: [ :change | change changeClassName = #ReExampleRoot ])
]
