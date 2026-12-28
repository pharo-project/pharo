"
I give an object the values of the object that it replaces in a class modification, slot by slot: an instance of a class whose shape changes (`ShInstanceMigration`), or the class itself with its class-side slots (`ShClassChange`).

I compare the slots of the old class with the ones of the new class by their name:

- A slot whose definition does not change stores its value in the same way: I copy its field as it is (`#copyFieldsOf:to:`), without running its code.
- A slot whose definition changes writes the value that the old one reads (`#convertValuesOf:to:`). So does a virtual slot, as it stores its value where it wants.
- A slot that is new or whose definition changes initializes the new object first, when it wants to (`#initializeSlotsOf:`).

## Design Rationale

- Copying the field of a slot that does not change keeps what `read:` does not answer: the subscribers of an `ObservableSlot`, the history of a `HistorySlot`, the values of a `ProcessLocalSlot` in the other processes, that a `LazySlot` was not read yet. And most modifications run no code of the slots in the commit.
- A hidden slot that initializes itself, such as the one where the property slots store their values, starts empty: the visible slots write their values in it. The old object and the new one must not share its content: the visible slots can have another place in it, and the modification can still fail.
- I read and write the fields with primitives that do not send a message to the objects: one can be a proxy.

## Variables

### Instance variables

- **oldFieldIndexes** (`Array` of `Integer`): the fields to copy as they are, in the old object.
- **newFieldIndexes** (`Array` of `Integer`): the same ones in the new object.
- **convertedFieldIndexes** (`Array` of `Integer`): the fields of the old object that the code of the slots converts, to know whether they changed since (`#object:hasConvertedFields:`). A virtual slot has none.
- **convertedSlots** (`OrderedCollection` of `Association`): each other slot of the old class with the slot of the same name of the new class, the hidden ones first.
- **initializedSlots** (`OrderedCollection` of `Slot`): the slots of the new class that initialize the new object, the hidden ones first.
"
Class {
	#name : 'ShSlotMigration',
	#superclass : 'Object',
	#instVars : [
		'oldFieldIndexes',
		'newFieldIndexes',
		'convertedSlots',
		'initializedSlots',
		'convertedFieldIndexes'
	],
	#category : 'Shift-ClassBuilder-Installer',
	#package : 'Shift-ClassBuilder',
	#tag : 'Installer'
}

{ #category : 'instance creation' }
ShSlotMigration class >> from: oldSlots to: newSlots [
	"The slots of a class and of its new version, inherited and hidden ones included, installed: they know their field"

	^ self new
		  compare: oldSlots with: newSlots;
		  yourself
]

{ #category : 'migrating' }
ShSlotMigration >> clearConvertedSlotsOf: aNewObject [
	"Forget the values that a former conversion wrote: a slot can accept only one"

	convertedSlots do: [ :pair | pair value isVirtual ifFalse: [ self object: aNewObject fieldAt: pair value index put: nil ] ]
]

{ #category : 'initialization' }
ShSlotMigration >> compare: oldSlots with: newSlots [
	"Choose how each new slot gets its value. The hidden slots come first: a visible slot can store its value in a hidden one"

	| oldSlotsByName keptSlots changedOldSlots |
	oldSlotsByName := Dictionary new.
	oldSlots do: [ :slot | oldSlotsByName at: slot name put: slot ].
	keptSlots := OrderedCollection new.
	changedOldSlots := OrderedCollection new.
	(newSlots reject: [ :slot | slot isVisible ]) , (newSlots select: [ :slot | slot isVisible ]) do: [ :newSlot |
		| oldSlot |
		oldSlot := oldSlotsByName at: newSlot name ifAbsent: [ nil ].
		(self is: newSlot sameAs: oldSlot) ifTrue: [ keptSlots add: oldSlot -> newSlot ] ifFalse: [
			newSlot wantsInitialization ifTrue: [ initializedSlots add: newSlot ].
			oldSlot ifNotNil: [
				changedOldSlots add: oldSlot.
				(self isFilledByOtherSlots: newSlot) ifFalse: [ convertedSlots add: oldSlot -> newSlot ] ] ] ].
	oldFieldIndexes := self fieldIndexesOf: (keptSlots collect: [ :pair | pair key ]).
	newFieldIndexes := self fieldIndexesOf: (keptSlots collect: [ :pair | pair value ]).
	convertedFieldIndexes := self fieldIndexesOf: changedOldSlots
]

{ #category : 'migrating' }
ShSlotMigration >> convertValuesOf: anOldObject to: aNewObject [
	"The slots whose definition changed, and the virtual ones, which store their value where they want: the new slot writes the value that the old one reads. When both are of the same kind and the field is nil, the old slot has no value yet, as a lazy slot that was not read: so does the new one, which can have another default value"

	convertedSlots do: [ :pair |
		| oldSlot newSlot |
		oldSlot := pair key.
		newSlot := pair value.
		(oldSlot class == newSlot class and: [ oldSlot isVirtual not and: [ (self object: anOldObject fieldAt: oldSlot index) isNil ] ])
			ifTrue: [ self object: aNewObject fieldAt: newSlot index put: nil ]
			ifFalse: [ newSlot write: (oldSlot read: anOldObject) to: aNewObject ] ]
]

{ #category : 'migrating' }
ShSlotMigration >> convertedFieldsOf: anOldObject [
	"The content of the fields of the slots whose values go through their code, to know later whether they changed: see #object:hasConvertedFields:"

	^ convertedFieldIndexes collect: [ :index | self object: anOldObject fieldAt: index ]
]

{ #category : 'migrating' }
ShSlotMigration >> copyFieldsOf: anOldObject to: aNewObject [
	"The slots whose definition did not change. No code of the slots runs, and no object is created: see ShClassModification>>#replaceOldObjects"

	1 to: oldFieldIndexes size do: [ :position | self object: aNewObject fieldAt: (newFieldIndexes at: position) put: (self object: anOldObject fieldAt: (oldFieldIndexes at: position)) ]
]

{ #category : 'private' }
ShSlotMigration >> fieldIndexesOf: slots [
	"The fields of slots, in their order. A virtual slot has none"

	^ (slots reject: [ :slot | slot isVirtual ]) flatCollect: [ :slot | slot index to: slot index + slot size - 1 ] as: Array
]

{ #category : 'initialization' }
ShSlotMigration >> initialize [

	super initialize.
	oldFieldIndexes := #(  ).
	newFieldIndexes := #(  ).
	convertedFieldIndexes := #(  ).
	convertedSlots := OrderedCollection new.
	initializedSlots := OrderedCollection new
]

{ #category : 'migrating' }
ShSlotMigration >> initializeSlotsOf: aNewObject [

	initializedSlots do: [ :slot | slot initialize: aNewObject ]
]

{ #category : 'private' }
ShSlotMigration >> is: aNewSlot sameAs: anOldSlot [
	"The same definition stores the value in the same way: the field is copied as it is"

	anOldSlot ifNil: [ ^ false ].
	(aNewSlot isVirtual or: [ anOldSlot isVirtual or: [ self isFilledByOtherSlots: aNewSlot ] ]) ifTrue: [ ^ false ].
	^ (anOldSlot hasSameDefinitionAs: aNewSlot) and: [ anOldSlot size = aNewSlot size ]
]

{ #category : 'private' }
ShSlotMigration >> isFilledByOtherSlots: aSlot [
	"A hidden slot that initializes itself, such as the BaseSlot of a PropertySlot, gets its content from the visible slots that store their value in it. Its old value is not copied: both objects would share it, at the places that the old slots use"

	^ aSlot isVisible not and: [ aSlot wantsInitialization ]
]

{ #category : 'testing' }
ShSlotMigration >> needsInitialization [
	"Answer whether slots initialize the new object"

	^ initializedSlots isNotEmpty
]

{ #category : 'private' }
ShSlotMigration >> object: anObject fieldAt: anIndex [
	"As Object>>#instVarAt:, without a message to anObject, which can be a proxy"

	<primitive: 73>
	^ thisContext object: anObject instVarAt: anIndex
]

{ #category : 'private' }
ShSlotMigration >> object: anObject fieldAt: anIndex put: aValue [
	"As Object>>#instVarAt:put:, without a message to anObject, which can be a proxy"

	<primitive: 74>
	^ thisContext object: anObject instVarAt: anIndex put: aValue
]

{ #category : 'testing' }
ShSlotMigration >> object: anOldObject hasConvertedFields: anArray [
	"Answer whether the fields that #convertedFieldsOf: answered are still the same. I create no object: see ShClassModification>>#replaceOldObjects"

	1 to: convertedFieldIndexes size do: [ :position | (self object: anOldObject fieldAt: (convertedFieldIndexes at: position)) == (anArray at: position) ifFalse: [ ^ false ] ].
	^ true
]

{ #category : 'testing' }
ShSlotMigration >> runsSlotCode [
	"Answer whether the new object gets values through the code of slots, not only by a copy of the fields"

	^ self needsInitialization or: [ convertedSlots isNotEmpty ]
]
