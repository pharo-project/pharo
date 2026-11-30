"
I am a refactoring for removing an instance variable. My changes are executed on the instance or class side.
"
Class {
	#name : 'ReRemoveInstanceVariableChange',
	#superclass : 'ReVariableChange',
	#category : 'Refactoring-Changes',
	#package : 'Refactoring-Changes'
}

{ #category : 'converting' }
ReRemoveInstanceVariableChange >> asUndoOperation [
	"My undo is made before I run, while my class still has the slot: it adds the slot back with its kind and arguments"

	| class |
	class := self changeClass.
	class ifNotNil: [ class slotNamed: self variable asSymbol ifFound: [ :slot | ^ changeFactory addSlot: slot copy to: class ] ].
	^ changeFactory addInstanceVariable: self variable to: class
]

{ #category : 'printing' }
ReRemoveInstanceVariableChange >> changeString [

	^ 'Remove instance variable <1s> from <2s>'
		  expandMacrosWith: self variable
		  with: self displayClassName
]

{ #category : 'private' }
ReRemoveInstanceVariableChange >> changeSymbol [

	^ #removeInstVarNamed:
]
