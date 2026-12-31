"
I am a refactory change for a class variable renaming. The refactoring api is implemented in my superclass, I just define the concrete ""sharedvariable"" renaming.
"
Class {
	#name : 'ReRenameClassVariableChange',
	#superclass : 'ReRenameVariableChange',
	#category : 'Refactoring-Changes',
	#package : 'Refactoring-Changes'
}

{ #category : 'private' }
ReRenameClassVariableChange >> addNewVariable [
	"The new class variable is a copy of the old one under the new name, so it keeps its kind and its arguments"

	| class |
	class := self changeClass.
	class addClassVariable: ((class classVariableNamed: oldName) copy name: newName asSymbol)
]

{ #category : 'private' }
ReRenameClassVariableChange >> copyOldValuesToNewVariable [

	| oldValue |
	oldValue := self changeClass classPool at: oldName ifAbsent: [ nil ].
	self changeClass classPool at: newName asSymbol put: oldValue
]

{ #category : 'printing' }
ReRenameClassVariableChange >> printOn: aStream [

	aStream
		nextPutAll: self displayClassName;
		nextPutAll: ' removeClassVarName: ';
		print: self oldName;
		nextPutAll: String newLine.
	aStream
		nextPutAll: self displayClassName;
		nextPutAll: ' addClassVarName: ';
		print: self newName
]

{ #category : 'private' }
ReRenameClassVariableChange >> removeOldVariable [
	(changeFactory removeClassVariable: oldName from: self changeClass)
		execute
]
