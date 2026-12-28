"
I test ReRenameClassDriver, the interactive renaming of a class.
"
Class {
	#name : 'ReRenameClassDriverTest',
	#superclass : 'TestCase',
	#category : 'Refactoring-UI-Tests-Driver',
	#package : 'Refactoring-UI-Tests',
	#tag : 'Driver'
}

{ #category : 'tests' }
ReRenameClassDriverTest >> testBrowseMethodsShowsTheMethodsThatWouldBeShadowed [

	| driver messageList tools shownMethods |
	messageList := MockObject new.
	messageList
		on: #browse:title:from:
		withArguments: { MockObject any. MockObject any. MockObject any }
		verify: [ :methods :title :aClass | shownMethods := methods ].
	tools := ToolRegistry new.
	tools register: messageList as: #messageList.

	driver := ReRenameClassDriver new
		          oldName: #ReClassToBeRenamedChild;
		          scopes: { (RBClassEnvironment classes: {
						          ReClassToBeRenamed.
						          ReClassToBeRenamedChild }) };
		          application: (StApplicationForRefactorDriverMock new tools: tools);
		          yourself.
	driver configureRefactoring.
	driver refactoring newName: #SharedVar.
	driver browseMethods.

	self assertCollection: (driver refactoring violations collect: [ :method | method selector ]) hasSameElements: #( checkBehaviorPrecondition ).
	self verify: messageList.
	self assertCollection: shownMethods hasSameElements: { (ReClassToBeRenamed >> #checkBehaviorPrecondition) }
]
