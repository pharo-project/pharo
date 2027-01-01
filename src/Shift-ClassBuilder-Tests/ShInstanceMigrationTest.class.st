"
I check how a modification of a hierarchy migrates the existing instances: only the classes whose instances change shape migrate them, and no value is lost.
"
Class {
	#name : 'ShInstanceMigrationTest',
	#superclass : 'ShClassModificationTest',
	#category : 'Shift-ClassBuilder-Tests-Installer',
	#package : 'Shift-ClassBuilder-Tests',
	#tag : 'Installer'
}

{ #category : 'tests' }
ShInstanceMigrationTest >> testInstancesThatAnswerAnotherClassKeepTheirValues [
	"A proxy answers the class of the object that it stands for. With many classes to migrate, the installer finds the instances in another way"

	| instance |
	self buildHierarchy.
	#( 'class ^ b class' 'a: anObject b: anotherObject a := anObject. b := anotherObject' 'values ^ { a . b }' ) do: [ :source | classFactory silentlyCompile: source in: root ].
	instance := subclassA new.
	instance perform: #a:b: with: 1 with: 2.

	self redefine: root slots: #( z a b ).
	self assert: (instance perform: #values) equals: #( 1 2 ).

	10 timesRepeat: [ classFactory make: [ :builder | builder superclass: subclassA ] ].
	self redefine: root slots: #( a z b ).
	self assert: (instance perform: #values) equals: #( 1 2 )
]

{ #category : 'tests' }
ShInstanceMigrationTest >> testInstancesThatAnswerOtherIndexedFieldsKeepTheirValues [
	"A proxy answers the indexed fields of the object that it stands for"

	| instance fields |
	self buildHierarchy.
	self redefine: root with: [ :builder | builder layoutClass: VariableLayout ].
	instance := subclassA new: 2.
	fields := Array with: 1 with: 2.
	fields withIndexDo: [ :value :index | instance basicAt: index put: value ].
	#( 'basicSize ^ 0' 'basicAt: anIndex ^ nil' 'basicAt: anIndex put: anObject ^ anObject' ) do: [ :source | classFactory silentlyCompile: source in: root ].

	self redefine: root slots: #( z a b ).

	self assert: (thisContext objectSize: instance) equals: 2.
	self assert: ((1 to: 2) collect: [ :index | thisContext object: instance basicAt: index ]) equals: fields
]

{ #category : 'tests' }
ShInstanceMigrationTest >> testLayoutThatCannotHoldTheIndexedFieldsIsRefused [
	"The store fails in the critical section, after some fields were copied"

	| class instance |
	class := classFactory make: [ :builder | builder layoutClass: VariableLayout ].
	instance := class new: 2.
	instance
		basicAt: 1 put: 1;
		basicAt: 2 put: 1000.

	self should: [ self redefine: class with: [ :builder | builder layoutClass: ByteLayout ] ] raise: ShClassModificationInterruptedError.

	self assert: class classLayout class equals: VariableLayout.
	self assert: ((1 to: 2) collect: [ :index | instance basicAt: index ]) equals: #( 1 1000 )
]

{ #category : 'tests' }
ShInstanceMigrationTest >> testModificationThatKeepsTheShapeOfTheInstancesMigratesNone [
	"The installer reads a virtual slot, such as a ComputedSlot, each time it migrates an instance"

	| migratedInstances |
	migratedInstances := OrderedCollection new.
	self buildHierarchyWithRootSlots: { (#computed => ComputedSlot with: [ :instance | migratedInstances add: instance ]) } subclassASlots: #( c ).
	self createInstancesOfEachClass.

	self redefine: root with: [ :builder | builder classSlots: #( counter ) ].
	self redefine: root with: [ :builder | builder sharedVariables: #( Shared ) ].
	self assertEmpty: migratedInstances.

	self redefine: root with: [ :builder | builder slots: { #z asSlot } , builder slots ].
	self assert: migratedInstances size equals: 3
]

{ #category : 'tests' }
ShInstanceMigrationTest >> testReadOnlyInstancesThatBecomeWeakAreWritable [
	"The virtual machine has no read-only weak object nor ephemeron"

	{
		WeakLayout.
		EphemeronLayout } do: [ :layoutClass |
			| instance |
			root := classFactory make: [ :builder |
				        builder
					        layoutClass: VariableLayout;
					        slots: #( a b ) ].
			instance := root new: 1.
			instance
				instVarNamed: #a put: self;
				beReadOnlyObject.

			self redefine: root with: [ :builder | builder layoutClass: layoutClass ].

			self assert: root classLayout class identicalTo: layoutClass.
			self assert: instance class identicalTo: root.
			self assert: (instance instVarNamed: #a) identicalTo: self.
			self deny: instance isReadOnlyObject.
			self assertHierarchyIsConsistent ]
]

{ #category : 'tests' }
ShInstanceMigrationTest >> testSlotThatDoesNotChangeRunsNoCode [
	"Its definition is the same, so it stores its value in the same way: the installer copies the field"

	| ranCode |
	self
		buildHierarchyWithRootSlots: {
			(#a => ShActionSlot).
			#b }
		subclassASlots: #( c ).
	self createInstancesOfEachClass.
	instances do: [ :instance | instance instVarNamed: #a put: 7 ].
	ranCode := false.
	(root slotNamed: #a)
		whenInitializingDo: [ :instance | ranCode := true ];
		whenReadDo: [ :instance | ranCode := true ];
		whenWrittenDo: [ :instance | ranCode := true ].

	self redefine: root with: [ :builder | builder slots: { #z asSlot } , builder slots ].

	self deny: ranCode.
	instances do: [ :instance | self assert: (instance instVarAt: 2) equals: 7 ]
]
