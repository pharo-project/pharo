"
I am an example for the tests of the drivers. I use a trait, and I have methods of my own.
"
Class {
	#name : 'ReExampleWithTrait',
	#superclass : 'Object',
	#traits : 'TReExample',
	#classTraits : 'TReExample classTrait',
	#instVars : [
		'instVar1'
	],
	#category : 'Refactoring-UI-Tests',
	#package : 'Refactoring-UI-Tests'
}

{ #category : 'comparing' }
ReExampleWithTrait >> = anObject [

	^ self class = anObject class and: [ self hash = anObject hash ]
]

{ #category : 'comparing' }
ReExampleWithTrait >> hash [

	^ instVar1 hash
]
