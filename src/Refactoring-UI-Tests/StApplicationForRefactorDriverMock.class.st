"
A mock application used by refactoring driver tests.

It records the last message received through #inform: so tests can assert the feedback reported to the user without opening any dialog. It answers the tools of the registry given with #tools:, so tests can check what a driver shows without opening a browser. It answers the dialog given with #selectMultipleDialog: when a driver lets the user select several items. It is installed on a driver through the #application: hook.
"
Class {
	#name : 'StApplicationForRefactorDriverMock',
	#superclass : 'Object',
	#instVars : [
		'shownMessage',
		'tools',
		'selectMultipleDialog'
	],
	#category : 'Refactoring-UI-Tests',
	#package : 'Refactoring-UI-Tests'
}

{ #category : 'interaction' }
StApplicationForRefactorDriverMock >> inform: aString [

	shownMessage := aString
]

{ #category : 'factory' }
StApplicationForRefactorDriverMock >> newSelectMultiple [

	^ selectMultipleDialog
]

{ #category : 'accessing' }
StApplicationForRefactorDriverMock >> selectMultipleDialog: aDialog [

	selectMultipleDialog := aDialog
]

{ #category : 'accessing' }
StApplicationForRefactorDriverMock >> shownMessage [

	^ shownMessage
]

{ #category : 'tool management' }
StApplicationForRefactorDriverMock >> toolNamed: aName [

	^ tools toolNamed: aName
]

{ #category : 'accessing' }
StApplicationForRefactorDriverMock >> tools: aToolRegistry [

	tools := aToolRegistry
]
