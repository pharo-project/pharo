"
I am an example for the tests of the drivers. I have methods with temporaries. One has the name of my instance variable.
"
Class {
	#name : 'ReExampleWithTemporaries',
	#superclass : 'Object',
	#instVars : [
		'instVar'
	],
	#category : 'Refactoring-UI-Tests',
	#package : 'Refactoring-UI-Tests'
}

{ #category : 'actions' }
ReExampleWithTemporaries >> doAction1 [

	| temp |
	temp := 35.
	^ temp
]

{ #category : 'actions' }
ReExampleWithTemporaries >> doAction2 [

	| instVar |
	instVar := 3.
	^ instVar
]

{ #category : 'initialization' }
ReExampleWithTemporaries >> initialize [

	<ignoreUnusedVariables: #( #instVar )>
	super initialize
]
