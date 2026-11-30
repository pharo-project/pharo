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

{ #category : 'accessing' }
ReAddInstanceVariableChange >> slot [
	"The slot I add, keeping its kind and its arguments, or nil when I add a plain instance variable"

	^ slot
]

{ #category : 'accessing' }
ReAddInstanceVariableChange >> slot: aSlot [

	slot := aSlot
]
