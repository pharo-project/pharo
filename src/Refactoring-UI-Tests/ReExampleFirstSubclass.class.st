"
I am an example for the tests of the drivers. I use the state of my superclass, and I have a method to pull up.
"
Class {
	#name : 'ReExampleFirstSubclass',
	#superclass : 'ReExampleRoot',
	#category : 'Refactoring-UI-Tests',
	#package : 'Refactoring-UI-Tests'
}

{ #category : 'accessing' }
ReExampleFirstSubclass >> accessingSharedVariable2 [

	^ Shared2
]

{ #category : 'accessing' }
ReExampleFirstSubclass >> methodForPullUp [

	^ 24
]
