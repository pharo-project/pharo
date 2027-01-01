"
I inject a failure in a modification of a hierarchy, in a slot or a subscriber, and check that the caller is told and that the classes stay consistent.
"
Class {
	#name : 'ShFailedClassModificationTest',
	#superclass : 'ShClassModificationTest',
	#category : 'Shift-ClassBuilder-Tests-Installer',
	#package : 'Shift-ClassBuilder-Tests',
	#tag : 'Installer'
}

{ #category : 'asserting' }
ShFailedClassModificationTest >> assertHierarchyIsUnchangedBy: aBlock [
	"aBlock is a modification that an injected error stops"

	| layouts |
	layouts := self hierarchyClasses collect: [ :class | class classLayout ].

	self should: aBlock raise: ShInjectedError.

	self assert: (self hierarchyClasses collect: [ :class | class classLayout ]) equals: layouts.
	self assertHierarchyIsConsistent.
	self assertInstancesHaveTheFieldsOfTheirClass
]

{ #category : 'tests' }
ShFailedClassModificationTest >> testFailingModificationLeavesNoPragmaOfItsClasses [
	"The methods of the class side of the new classes, which know their metaclass, were found as installed ones"

	| pragmasOfTheHierarchy pragmas |
	self buildHierarchyWithRootSlots: #( a b ) subclassASlots: { (#c => ShActionSlot) }.
	self hierarchyClasses do: [ :class | classFactory silentlyCompile: 'withPragma <shFailedModificationPragma>' in: class class ].
	(subclassA slotNamed: #c) whenInstalledDo: [ :class | ShInjectedError signal ].
	pragmasOfTheHierarchy := [
		                         | names |
		                         names := self hierarchyClasses collect: [ :class | class class name ].
		                         (Pragma allNamed: #shFailedModificationPragma) select: [ :pragma | names includes: pragma method methodClass name ] ].
	pragmas := pragmasOfTheHierarchy value.
	self assert: pragmas size equals: self hierarchyClasses size.

	self should: [ self redefine: root slots: #( z a b ) ] raise: ShInjectedError.
	self assertCollection: pragmasOfTheHierarchy value hasSameElements: pragmas.

	(subclassA slotNamed: #c) whenInstalledDo: [ :class |  ].
	self redefine: root slots: #( z a b ).
	self assertCollection: (pragmasOfTheHierarchy value collect: [ :pragma | pragma method ]) hasSameElements: (self hierarchyClasses collect: [ :class | class class >> #withPragma ])
]

{ #category : 'tests' }
ShFailedClassModificationTest >> testFailingSlotOfASubclassChangesNothing [
	"The installer builds every class of the hierarchy before it replaces any"

	self buildHierarchyWithRootSlots: #( a b ) subclassASlots: { (#c => ShActionSlot) }.
	self createInstancesOfEachClass.
	(subclassA slotNamed: #c) whenInstalledDo: [ :class | ShInjectedError signal ].

	self assertHierarchyIsUnchangedBy: [ self redefine: root slots: #( z a b ) ]
]

{ #category : 'tests' }
ShFailedClassModificationTest >> testFailingSlotWhileTheInstancesAreCopiedChangesNothing [
	"The instances are copied before anything is replaced. The new version of the root also has a slot and class variables of the root: they must not change"

	self
		buildHierarchyWithRootSlots: {
			(#a => ShActionSlot).
			#b }
		subclassASlots: #( c ).
	self redefine: root with: [ :builder | builder sharedVariables: #( Kept ) ].
	root writeClassVariableNamed: #Kept value: 1.
	self createInstancesOfEachClass.
	(root slotNamed: #a) whenReadDo: [ :instance | ShInjectedError signal ].

	self assertHierarchyIsUnchangedBy: [
		self redefine: root with: [ :builder |
			builder
				slots: {
					#z.
					#a.
					(root slotNamed: #b) };
				sharedVariables: root classVariables , { #Added asClassVariable } ] ].

	self assert: root classVarNames asArray equals: #( Kept ).
	self assert: (root readClassVariableNamed: #Kept) equals: 1
]

{ #category : 'tests' }
ShFailedClassModificationTest >> testFailingSubscribersAreSignalledTogetherAtTheEnd [
	"The classes are announced once all are replaced. Each error keeps a copy of the stack where it was signalled, for the debugger"

	| announcedNames finishError |
	self buildHierarchy.
	self createInstancesOfEachClass.
	announcedNames := OrderedCollection new.
	self class codeChangeAnnouncer when: ClassModificationApplied do: [ :announcement | announcedNames add: announcement classAffected name ] for: self.
	self failWhenAnnouncing: root.
	self failWhenAnnouncing: subclassA.

	[ self redefine: root slots: #( z a b ) ] on: ShClassModificationFinishError do: [ :error | finishError := error ].

	self assert: finishError errors size equals: 2.
	finishError errors do: [ :error |
		self assert: error class identicalTo: ShInjectedError.
		self assert: error signalerContext sender isNotNil ].
	self assertCollection: announcedNames hasSameElements: (self hierarchyClasses collect: [ :class | class name ]).
	self assert: (root hasSlotNamed: #z).
	self assertHierarchyIsConsistent.
	self assertInstancesHaveTheFieldsOfTheirClass
]

{ #category : 'tests' }
ShFailedClassModificationTest >> testModifyingASuperclassOfTheMetaclassesIsRefused [
	"It would replace every class of the system"

	{
		Object.
		Behavior.
		ClassDescription.
		Class } do: [ :class |
			| layout |
			layout := class classLayout.

			self
				should: [ DangerousClassNotifier disableDuring: [ self redefine: class with: [ :builder | builder slots: (builder slots copyWith: #added asSlot) ] ] ]
				raise: Error
				whoseDescriptionIncludes: 'cannot be modified'
				description: 'the modification must be refused before it builds a class'.

			self assert: class classLayout identicalTo: layout ]
]
