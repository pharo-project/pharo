"
I am a slot of my own kind, with an argument, my tag. The push-down and pull-up tests check that moving a slot keeps its kind and its argument.
"
Class {
	#name : 'ReTransformationMockSlot',
	#superclass : 'InstanceVariableSlot',
	#instVars : [
		'tag'
	],
	#category : 'Refactoring-Transformations-Tests-Test',
	#package : 'Refactoring-Transformations-Tests',
	#tag : 'Test'
}

{ #category : 'instance creation' }
ReTransformationMockSlot class >> named: aSymbol tag: anObject [

	^ (self named: aSymbol)
		  tag: anObject;
		  yourself
]

{ #category : 'comparing' }
ReTransformationMockSlot >> = other [

	^ super = other and: [ tag = other tag ]
]

{ #category : 'comparing' }
ReTransformationMockSlot >> hasSameDefinitionAs: otherSlot [
	"My tag is part of my definition, as a slot's arguments are"

	^ (super hasSameDefinitionAs: otherSlot) and: [ tag = otherSlot tag ]
]

{ #category : 'comparing' }
ReTransformationMockSlot >> hash [

	^ super hash bitXor: tag hash
]

{ #category : 'accessing' }
ReTransformationMockSlot >> tag [

	^ tag
]

{ #category : 'accessing' }
ReTransformationMockSlot >> tag: anObject [

	tag := anObject
]
