"
I am a slot with a parameter, which Ring does not know, for the tests of Ring
"
Class {
	#name : 'RGMockSlot',
	#superclass : 'InstanceVariableSlot',
	#instVars : [
		'default'
	],
	#category : 'Ring-Core-Tests-Mocks',
	#package : 'Ring-Core-Tests',
	#tag : 'Mocks'
}

{ #category : 'accessing' }
RGMockSlot >> default [

	^ default
]

{ #category : 'accessing' }
RGMockSlot >> default: anObject [

	default := anObject
]

{ #category : 'comparing' }
RGMockSlot >> hasSameDefinitionAs: otherSlot [

	^ (super hasSameDefinitionAs: otherSlot) and: [ default = otherSlot default ]
]

{ #category : 'printing' }
RGMockSlot >> printOn: aStream [
	"Ring takes the expression of the slot from here"

	super printOn: aStream.
	aStream
		nextPutAll: ' default: ';
		print: default
]
