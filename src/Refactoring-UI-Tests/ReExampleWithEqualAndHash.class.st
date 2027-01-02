"
I am an example for the tests of the drivers. I already have the methods to compare objects.
"
Class {
	#name : 'ReExampleWithEqualAndHash',
	#superclass : 'Object',
	#instVars : [
		'instVar1',
		'instVar2'
	],
	#category : 'Refactoring-UI-Tests',
	#package : 'Refactoring-UI-Tests'
}

{ #category : 'comparing' }
ReExampleWithEqualAndHash >> = anObject [

	^ self class = anObject class and: [ self hash = anObject hash ]
]

{ #category : 'comparing' }
ReExampleWithEqualAndHash >> hash [

	^ instVar1 hash bitXor: instVar2 hash
]

{ #category : 'accessing' }
ReExampleWithEqualAndHash >> instVar1 [

	^ instVar1
]

{ #category : 'accessing' }
ReExampleWithEqualAndHash >> instVar2 [

	^ instVar2
]
