"
I am an example for the tests of the drivers. I use the other examples from outside.
"
Class {
	#name : 'ReExampleClient',
	#superclass : 'Object',
	#category : 'Refactoring-UI-Tests',
	#package : 'Refactoring-UI-Tests'
}

{ #category : 'accessing' }
ReExampleClient >> exampleCountOf: anExample [

	^ anExample exampleCount
]

{ #category : 'instance creation' }
ReExampleClient >> newRoot [

	^ ReExampleRoot new
]
