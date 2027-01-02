"
I am an example for the tests of the drivers. I have a method to pull up which uses super.
"
Class {
	#name : 'ReExampleLeaf',
	#superclass : 'ReExampleFirstSubclass',
	#category : 'Refactoring-UI-Tests',
	#package : 'Refactoring-UI-Tests'
}

{ #category : 'accessing' }
ReExampleLeaf >> methodWithSuperSend [

	^ super methodWithSuperSend
]
