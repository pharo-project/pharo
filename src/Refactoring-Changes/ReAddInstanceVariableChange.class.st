"
I am a refactoring for a instance  variable addition. My changes are executed on the instance or class side.
"
Class {
	#name : 'ReAddInstanceVariableChange',
	#superclass : 'ReVariableChange',
	#instVars : [
		'slot'
	],
	#category : 'Refactoring-Changes',
	#package : 'Refactoring-Changes'
}

{ #category : 'comparing' }
ReAddInstanceVariableChange >> = aChange [
	"Adding a slot is the same change only with a slot of the same definition: kind, name and arguments"

	^ super = aChange and: [
		  slot ifNil: [ aChange slot isNil ] ifNotNil: [ aChange slot isNotNil and: [ slot hasSameDefinitionAs: aChange slot ] ] ]
]

{ #category : 'converting' }
ReAddInstanceVariableChange >> asUndoOperation [

	^ changeFactory
		  removeInstanceVariable: self variable
		  from: self changeClass
]

{ #category : 'private' }
ReAddInstanceVariableChange >> changeObject [
	"A copy, so that the slot I add is never one a class already owns"

	^ slot ifNil: [ self variable ] ifNotNil: [ slot copy ]
]

{ #category : 'printing' }
ReAddInstanceVariableChange >> changeString [

	^ 'Add instance variable <1s> to <2s>'
		  expandMacrosWith: self variable
		  with: self displayClassName
]

{ #category : 'private' }
ReAddInstanceVariableChange >> changeSymbol [

	^ slot ifNil: [ #addInstVarNamed: ] ifNotNil: [ #addSlot: ]
]

{ #category : 'comparing' }
ReAddInstanceVariableChange >> hash [

	^ super hash bitXor: slot class hash
]

{ #category : 'printing' }
ReAddInstanceVariableChange >> printOn: aStream [
	"With a slot, the expression that adds it"

	slot ifNil: [ ^ super printOn: aStream ].
	aStream
		nextPutAll: self displayClassName;
		nextPutAll: ' addSlot: (';
		nextPutAll: slot definitionString;
		nextPut: $)
]

{ #category : 'accessing' }
ReAddInstanceVariableChange >> slot [
	"The slot I add, keeping its kind and its arguments, or nil when I add a plain instance variable"

	^ slot
]

{ #category : 'accessing' }
ReAddInstanceVariableChange >> slot: aSlot [

	slot := aSlot
]
