"
I am a slot of my own kind, with an argument, my tag. The refactoring tests check that changing or moving a slot keeps its kind and its argument.
"
Class {
	#name : 'ReChangeMockSlot',
	#superclass : 'InstanceVariableSlot',
	#instVars : [
		'tag'
	],
	#category : 'Refactoring-Changes-Tests',
	#package : 'Refactoring-Changes-Tests'
}

{ #category : 'instance creation' }
ReChangeMockSlot class >> named: aSymbol tag: anObject [

	^ (self named: aSymbol)
		  tag: anObject;
		  yourself
]

{ #category : 'comparing' }
ReChangeMockSlot >> = other [

	^ super = other and: [ tag = other tag ]
]

{ #category : 'comparing' }
ReChangeMockSlot >> hasSameDefinitionAs: otherSlot [
	"My tag is part of my definition, as a slot's arguments are"

	^ (super hasSameDefinitionAs: otherSlot) and: [ tag = otherSlot tag ]
]

{ #category : 'comparing' }
ReChangeMockSlot >> hash [

	^ super hash bitXor: tag hash
]

{ #category : 'accessing' }
ReChangeMockSlot >> tag [

	^ tag
]

{ #category : 'accessing' }
ReChangeMockSlot >> tag: anObject [

	tag := anObject
]
