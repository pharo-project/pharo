"
I am an example for the tests of the drivers. I am the root of a small hierarchy, with variables that are used and variables that are not.
"
Class {
	#name : 'ReExampleRoot',
	#superclass : 'Object',
	#instVars : [
		'usedVar',
		'unusedVar1',
		'unusedVar2'
	],
	#classVars : [
		'Shared1',
		'Shared2'
	],
	#category : 'Refactoring-UI-Tests',
	#package : 'Refactoring-UI-Tests'
}

{ #category : 'accessing' }
ReExampleRoot >> accessing [

	^ usedVar
]

{ #category : 'accessing' }
ReExampleRoot >> accessingSharedVariable [

	^ Shared1
]

{ #category : 'initialization' }
ReExampleRoot >> initialize [

	<ignoreUnusedVariables: #( #unusedVar1 #unusedVar2 )>
	super initialize
]

{ #category : 'accessing' }
ReExampleRoot >> methodForPushDown [

	^ 42
]

{ #category : 'accessing' }
ReExampleRoot >> methodWithSuperSend [

	^ 11
]

{ #category : 'instance creation' }
ReExampleRoot >> newFirstSubclass [

	"The tests give the name of a shared variable to my subclass, and this reference would be shadowed"

	^ ReExampleFirstSubclass new
]
