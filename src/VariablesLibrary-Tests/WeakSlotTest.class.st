Class {
	#name : 'WeakSlotTest',
	#superclass : 'SlotSilentTest',
	#category : 'VariablesLibrary-Tests-Tests',
	#package : 'VariablesLibrary-Tests',
	#tag : 'Tests'
}

{ #category : 'tests' }
WeakSlotTest >> testClassSideKeepsItsValueWhenTheClassSideChanges [

	| slot |
	slot := #slot1 => WeakSlot.
	aClass := self make: [ :builder | builder classSlots: { slot } ].
	slot write: Object to: aClass.

	aClass := self make: [ :builder |
		          builder classSlots: {
			          (#slot1 => WeakSlot).
			          (#slot2 => InstanceVariableSlot) } ].

	self assert: (aClass class hasSlotNamed: #slot2).
	self assert: ((aClass class slotNamed: #slot1) read: aClass) equals: Object
]

{ #category : 'tests' }
WeakSlotTest >> testReadWeakSlotCompiled [
	| object slot |
	<ignoreNotImplementedSelectors: #(slot1: slot1)>
	slot := #slot1 => WeakSlot.
	aClass := self make: [ :builder | builder slots: {slot} ].
	self assert: (aClass hasSlotNamed: #slot1).

	object := aClass new.

	"now compile an accessor and read"
	self compileAccessorsFor: slot.
	self assert: object slot1 equals: nil
]

{ #category : 'tests' }
WeakSlotTest >> testReadWriteWeakSlotReflective [
	| slot object |
	slot := #slot1 => WeakSlot.
	aClass := self make: [ :builder | builder slots: {slot} ].
	self assert: (aClass hasSlotNamed: #slot1).
	object := aClass new.

	slot write: 5 to: object.
	self assert: (slot read: object) equals: 5
]

{ #category : 'tests' }
WeakSlotTest >> testWeakSlotIsWeak [
	| slot object |
	slot := #slot1 => WeakSlot.
	aClass := self make: [ :builder | builder slots: {slot} ].
	self assert: (aClass hasSlotNamed: #slot1).
	object := aClass new.

	slot write: Object new to: object.
	Smalltalk garbageCollect.
	"the value is GCed and we get nil"
	self assert: (slot read: object) equals: nil
]

{ #category : 'tests' }
WeakSlotTest >> testWriteWeakSlotCompiled [
	| slot object |
	<ignoreNotImplementedSelectors: #(slot1 slot1:)>
	slot := #slot1 => WeakSlot.
	aClass := self make: [ :builder | builder slots: {slot} ].
	self assert: (aClass hasSlotNamed: #slot1).

	object := aClass new.

	"now compile an accessor and write"
	self compileAccessorsFor: slot.
	object slot1: 10.
	self assert: object slot1 equals: 10
]
