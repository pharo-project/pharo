Class {
	#name : 'ComputedSlotTest',
	#superclass : 'SlotSilentTest',
	#category : 'VariablesLibrary-Tests-Tests',
	#package : 'VariablesLibrary-Tests',
	#tag : 'Tests'
}

{ #category : 'tests' }
ComputedSlotTest >> testDefinitionString [

	| formatter |
	"The definition prints the block with the current formatter: use the one of AST-Core"
	formatter := OCProgramNode formatterClass.
	[
	OCProgramNode formatterClass: OCSimpleFormatter.
	self assert: (#slot1 => ComputedSlot with: [ :obj | 3 + 2 ]) definitionString equals: '#slot1 => ComputedSlot with: [:obj |  3 + 2 ]'.
	self assert: (#slot1 => ComputedSlot with: #class) definitionString equals: '#slot1 => ComputedSlot with: #class' ] ensure: [
		OCProgramNode formatterClass: formatter ]
]

{ #category : 'tests' }
ComputedSlotTest >> testHasSameDefinitionAs [

	| slot |
	slot := #slot1 => ComputedSlot with: [ :obj | 3 + 2 ].

	self assert: (slot hasSameDefinitionAs: (#slot1 => ComputedSlot with: [ :obj | 3 + 2 ])).
	self deny: (slot hasSameDefinitionAs: (#slot1 => ComputedSlot with: [ :obj | 1 + 2 ])).
	self deny: (slot hasSameDefinitionAs: (#slot2 => ComputedSlot with: [ :obj | 3 + 2 ]))
]

{ #category : 'tests' }
ComputedSlotTest >> testReadComputedSlotCompiled [
	| object slot |
	<ignoreNotImplementedSelectors: #(slot1)>

	slot := #slot1 => ComputedSlot with: [:obj | 3 + 2 ].
	aClass := self make: [ :builder | builder slots: {slot} ].
	self assert: (aClass hasSlotNamed: #slot1).

	object := aClass new.

	"The slot is virtual and does not use memory"
	self assert: object basicSize  equals: 0.

	"now compile an accessor and read"
	self compileAccessorsFor: slot.
	self assert: object slot1 equals: 5
]

{ #category : 'tests' }
ComputedSlotTest >> testReadComputedSlotReflective [
	| slot object |
	slot := #slot1 => ComputedSlot with: [:obj | 3 + 2 ].
	aClass := self make: [ :builder | builder slots: {slot} ].
	self assert: (aClass hasSlotNamed: #slot1).
	object := aClass new.

	self assert: (slot read: object) equals: 5
]

{ #category : 'tests' }
ComputedSlotTest >> testReadComputedSlotReflectiveNoArg [
	| slot object |
	slot := #slot1 => ComputedSlot with: [3 + 2 ].
	aClass := self make: [ :builder | builder slots: {slot} ].
	self assert: (aClass hasSlotNamed: #slot1).

	object := aClass new.

	self assert: (slot read: object) equals: 5
]

{ #category : 'tests' }
ComputedSlotTest >> testWriteComputedSlotCompiled [
	| slot object |
	<ignoreNotImplementedSelectors: #(slot1: slot1)>
	slot := #slot1 => ComputedSlot with: [:obj | 3 + 2 ].
	aClass := self make: [ :builder | builder slots: {slot} ].
	self assert: (aClass hasSlotNamed: #slot1).

	object := aClass new.

	"now compile an accessor and write"
	self compileAccessorsFor: slot.
	object slot1: 10.
	"the write is ignored"
	self assert: object slot1 equals: 5
]
