"
I am a refactory change for a instance variable renaming. The RBRefactory api is implemented in my superclass, I just define the concrete ""instance variable"" renaming.
"
Class {
	#name : 'ReRenameInstanceVariableChange',
	#superclass : 'ReRenameVariableChange',
	#category : 'Refactoring-Changes',
	#package : 'Refactoring-Changes'
}

{ #category : 'private' }
ReRenameInstanceVariableChange >> addNewVariable [
	"The new slot is a copy of the old one under the new name, so it keeps its kind and its arguments"

	| class |
	class := self changeClass.
	(class allInstVarNames includes: newName) ifTrue: [ ^ self ].
	class addSlot: ((class slotNamed: oldName) copy name: newName asSymbol)
]

{ #category : 'private' }
ReRenameInstanceVariableChange >> asText [

	^ self printString
]

{ #category : 'private' }
ReRenameInstanceVariableChange >> copyOldValuesToNewVariable [

	self changeClass withAllSubclasses do: [ :class |
		class allInstances
			do: [ :each | each instVarNamed: newName asString put: (each instVarNamed: oldName asString) ] ]
]

{ #category : 'printing' }
ReRenameInstanceVariableChange >> printOn: aStream [

	aStream
		nextPutAll: self displayClassName;
		nextPutAll: ' removeInstVarName: ';
		print: self oldName;
		nextPutAll: String newLine.
	aStream
		nextPutAll: self displayClassName;
		nextPutAll: ' addInstVarName: ';
		print: self newName
]

{ #category : 'private' }
ReRenameInstanceVariableChange >> removeOldVariable [

	(self changeClass allInstVarNames includes: oldName) ifTrue: [
		(changeFactory
			 removeInstanceVariable: oldName
			 from: self changeClass) execute ]
]
