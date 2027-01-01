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
	"My undo is made before I run, while my class still defines the slot: it adds the slot back with its kind and arguments, and copies it when it runs"

	self changeClass ifNotNil: [ :class |
		class localSlots
			detect: [ :each | each name = self variable asSymbol ]
			ifFound: [ :slot | ^ changeFactory addSlot: slot to: class ] ].
	^ changeFactory addInstanceVariable: self variable to: self changeClass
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
