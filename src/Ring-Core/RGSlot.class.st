Class {
	#name : 'RGSlot',
	#superclass : 'RGVariable',
	#category : 'Ring-Core-Kernel',
	#package : 'Ring-Core',
	#tag : 'Kernel'
}

{ #category : 'bootstrap' }
RGSlot >> accept: anInterpreter assign: aValue inNode: aVariableNode [
	self error: #TBD
]

{ #category : 'visiting' }
RGSlot >> acceptVisitor: aProgramNodeVisitor node: aNode [
	^ aProgramNodeVisitor visitInstanceVariableNode: aNode
]

{ #category : 'managing container' }
RGSlot >> addoptToParentStub [

	super addoptToParentStub.
	self parent addSlot: self
]

{ #category : 'managing container' }
RGSlot >> defaultParentStub [

	^ self defaultFixedLayoutStub
]

{ #category : 'accessing' }
RGSlot >> definingClass [
	"Same protocol as Slot. Ring does not know that a slot comes from a trait."

	^ self parent parent
]

{ #category : 'accessing' }
RGSlot >> definitionString [

	^ String streamContents: [ :aStream |
		aStream nextPutAll: '#'; nextPutAll: self name]
]

{ #category : 'testing' }
RGSlot >> isDefinedByOwningClass [
	"Same protocol as Slot. Ring does not know that a slot comes from a trait."

	^ true
]

{ #category : 'testing' }
RGSlot >> isInstanceVariable [
	^ true
]

{ #category : 'testing - types' }
RGSlot >> isSlot [

	^ true
]

{ #category : 'accessing' }
RGSlot >> name: aString [

	self parent parent announceDefinitionChangeDuring: [
		super name: aString ]
]
