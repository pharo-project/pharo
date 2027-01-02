"
I am an example for the tests of the drivers. I have only accessors, so the drivers can generate methods for me.
"
Class {
	#name : 'ReExampleWithAccessors',
	#superclass : 'Object',
	#instVars : [
		'instVar1',
		'instVar2'
	],
	#category : 'Refactoring-UI-Tests',
	#package : 'Refactoring-UI-Tests'
}

{ #category : 'accessing' }
ReExampleWithAccessors >> instVar1 [

	^ instVar1
]

{ #category : 'accessing' }
ReExampleWithAccessors >> instVar2 [

	^ instVar2
]
