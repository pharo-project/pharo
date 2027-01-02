"
I am an example for the tests of the drivers. I have methods with arguments, and methods that send messages to myself.
"
Class {
	#name : 'ReExampleWithMessages',
	#superclass : 'Object',
	#category : 'Refactoring-UI-Tests',
	#package : 'Refactoring-UI-Tests'
}

{ #category : 'accessing' }
ReExampleWithMessages >> called: anObject on: aBlock [

	^ aBlock value: anObject
]

{ #category : 'printing' }
ReExampleWithMessages >> displayName [

	^ 'Examples: ' , self exampleCount asString
]

{ #category : 'accessing' }
ReExampleWithMessages >> exampleCount [

	^ 3
]

{ #category : 'accessing' }
ReExampleWithMessages >> renameThisMethod: anObject [

	^ self
]

{ #category : 'accessing' }
ReExampleWithMessages >> sendRenameThisMethod [

	^ self renameThisMethod: 5
]

{ #category : 'accessing' }
ReExampleWithMessages >> sendRenameThisMethodAgain [

	^ self renameThisMethod: 6
]

{ #category : 'accessing' }
ReExampleWithMessages >> textInput: html name: aString symbol: aSymbol [

	^ { html. aString. aSymbol }
]
