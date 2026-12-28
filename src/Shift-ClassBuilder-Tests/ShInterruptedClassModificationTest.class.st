"
I check a class modification that does not run at once: a process terminates it, or the code of a slot waits, creates an instance, changes a value, modifies a class or signals an exception. Whatever happens, the modification replaces every instance of the old classes, or changes nothing.

An instance left behind would have the new class with the fields of the old one: reading its last slot reads the memory after it. `#assertInstancesHaveTheFieldsOfTheirClass` checks it.

A `ShActionSlot` runs the code: the hierarchy has it and the modification replaces it by a plain slot, so that the installer reads the instances through it, or the opposite, so that the installer writes them.
"
Class {
	#name : 'ShInterruptedClassModificationTest',
	#superclass : 'ShClassModificationTest',
	#category : 'Shift-ClassBuilder-Tests-Installer',
	#package : 'Shift-ClassBuilder-Tests',
	#tag : 'Installer'
}

{ #category : 'asserting' }
ShInterruptedClassModificationTest >> assertHierarchyIsModified [
	"The tests add the slot z before the slot c of the subclass"

	self assert: root instVarNames equals: #( a b z ).
	self assertHierarchyIsConsistent.
	self assertInstancesHaveTheFieldsOfTheirClass
]

{ #category : 'asserting' }
ShInterruptedClassModificationTest >> assertHierarchyIsNotModified [

	self assert: root instVarNames equals: #( a b ).
	self assertHierarchyIsConsistent.
	self assertInstancesHaveTheFieldsOfTheirClass
]

{ #category : 'building' }
ShInterruptedClassModificationTest >> buildHierarchyWhereReading: aBlock [
	"Build the hierarchy with one instance of each class. aBlock is evaluated when the installer reads the slot a of an instance, and answers its value"

	self
		buildHierarchyWithRootSlots: {
			(#a => ShActionSlot).
			#b }
		subclassASlots: #( c ).
	self createInstancesOfEachClass.
	(root slotNamed: #a) whenReadDo: aBlock
]

{ #category : 'tests' }
ShInterruptedClassModificationTest >> testClassModifiedByTheCodeOfASlotIsNotReplaced [

	self buildHierarchyWhereReading: [ :instance | (root includesSelector: #added) ifFalse: [ classFactory silentlyCompile: 'added ^ 1' in: root ] ].

	self
		should: [ self redefine: root slots: #( a b z ) ]
		raise: Error
		whoseDescriptionIncludes: 'changed during its modification'
		description: 'the commit must see the modification of the root by the slot'.

	self assert: (root includesSelector: #added).
	self assertHierarchyIsNotModified
]

{ #category : 'tests' }
ShInterruptedClassModificationTest >> testExceptionInTheCriticalSectionIsSignalledToTheCaller [
	"With the stack where it was signalled, to debug it"

	| modification |
	modification := ShClassModification new.
	{
		ShInjectedError.
		Warning.
		Halt } do: [ :exceptionClass |
			[
				modification critical: [ exceptionClass signal ].
				self fail ] on: ShClassModificationInterruptedError do: [ :error |
					self assert: error exception class identicalTo: exceptionClass.
					self assert: error exception signalerContext receiver identicalTo: self ] ]
]

{ #category : 'tests' }
ShInterruptedClassModificationTest >> testInstanceCreatedByAnotherProcessWhileAHandlerWaitsIsMigrated [
	"As in a debugger: other processes run until the user proceeds"

	| oldRoot lateInstance created |
	self buildHierarchyWhereReading: [ :instance | ZeroDivide new signal ].
	oldRoot := root.
	created := Semaphore new.

	[ self redefine: root slots: #( a b z ) ] on: ZeroDivide do: [ :error |
		lateInstance ifNil: [
			[
				lateInstance := oldRoot new.
				created signal ] fork.
			self deny: (created waitTimeoutSeconds: 10) ].
		error resume: 7 ].

	self assert: lateInstance class identicalTo: root.
	self assertHierarchyIsModified
]

{ #category : 'tests' }
ShInterruptedClassModificationTest >> testInstancesCreatedEachTimeACopyInitializesAreMigrated [
	"A process of higher priority creates an instance each time a copy initializes. The copies of these instances initialize in the critical section, where this process does not run"

	| oldRoot slot lateInstances creation creator |
	self buildHierarchy.
	self createInstancesOfEachClass.
	oldRoot := root.
	lateInstances := OrderedCollection new.
	creation := Semaphore new.
	creator := [
		           [
			           creation wait.
			           lateInstances add: oldRoot basicNew ] repeat ] forkAt: Processor activeProcess priority + 1.
	slot := #z => ShActionSlot.
	slot whenInitializingDo: [ :instance | creation signal ].

	[
		self redefine: root slots: {
			slot.
			#a.
			#b } ] ensure: [ creator terminate ].

	self assert: (root hasSlotNamed: #z).
	self assert: lateInstances size > instances size.
	lateInstances do: [ :instance | self assert: instance class identicalTo: root ].
	self assertInstancesHaveTheFieldsOfTheirClass.
	self assertHierarchyIsConsistent
]

{ #category : 'tests' }
ShInterruptedClassModificationTest >> testLateInstanceIsReadOnBehalfOfTheProcessThatModifies [
	"The instance is created after the commit read the others: it is read by the process of the critical section. The code of the slot must see the process that modifies the class"

	| oldRoot lateInstance processes |
	processes := OrderedCollection new.
	self buildHierarchyWhereReading: [ :instance |
		lateInstance ifNil: [ lateInstance := oldRoot basicNew ].
		processes add: Processor activeProcess.
		7 ].
	oldRoot := root.

	self redefine: root slots: #( a b z ).

	self assert: processes asArray equals: (Array new: 4 withAll: Processor activeProcess).
	self assertHierarchyIsModified
]

{ #category : 'tests' }
ShInterruptedClassModificationTest >> testNotificationInTheCriticalSectionRunsItsDefaultAction [

	self
		assert: (ShClassModification new critical: [
			 Notification signal.
			 7 ])
		equals: 7
]

{ #category : 'tests' }
ShInterruptedClassModificationTest >> testSlotThatAlwaysCreatesAnInstanceStopsTheModification [

	self buildHierarchyWhereReading: [ :instance | root basicNew ].

	self should: [ self redefine: root slots: #( a b z ) ] raise: ShClassModificationInterruptedError withExceptionDo: [ :error | self assert: error exception isNil ].

	self assertHierarchyIsNotModified
]

{ #category : 'tests' }
ShInterruptedClassModificationTest >> testTerminatingTheModificationRightAfterTheBecomeKeepsTheUsersOfTheTraits [
	"The test has a higher priority than the modification. The critical section wakes it up: it runs before the process that modifies the class, as soon as the classes are replaced, and terminates it. To run code in the critical section, the slot of the instance creates another one: it is read there"

	| oldTrait newTrait oldRoot instance lateInstance awake process |
	oldTrait := classFactory make: [ :builder | builder beTrait ].
	newTrait := classFactory make: [ :builder | builder beTrait ].
	root := classFactory make: [ :builder |
		        builder
			        traits: oldTrait;
			        slots: { (#a => ShActionSlot) } ].
	oldRoot := root.
	instance := root new.
	awake := Semaphore new.
	(root slotNamed: #a) whenReadDo: [ :each |
		lateInstance ifNil: [ lateInstance := oldRoot basicNew ].
		each == lateInstance ifTrue: [ awake signal ].
		7 ].

	process := [
		           self redefine: root with: [ :builder |
			           builder
				           traits: newTrait;
				           slots: #( a z ) ] ] forkAt: Processor activeProcess priority - 1.
	self deny: (awake waitTimeoutSeconds: 10).
	process terminate.

	self assert: root instVarNames equals: #( a z ).
	self assert: (instance instVarNamed: #a) equals: 7.
	self assertEmpty: oldTrait users.
	self assertCollection: newTrait users hasSameElements: { root }.
	self assertEmpty: (ClassInvariantChecker violationsOf: {
		 oldTrait.
		 newTrait.
		 root })
]

{ #category : 'tests' }
ShInterruptedClassModificationTest >> testTerminatingTheModificationWhileALateInstanceWaitsChangesNothing [
	"The instance is created after the commit read the others: it is read in the critical section, by another process, which must stop too"

	| oldRoot lateInstance entered release process |
	entered := Semaphore new.
	release := Semaphore new.
	self buildHierarchyWhereReading: [ :instance |
		lateInstance ifNil: [ lateInstance := oldRoot basicNew ].
		instance == lateInstance ifTrue: [
			entered signal.
			release wait ] ].
	oldRoot := root.

	process := [ self redefine: root slots: #( a b z ) ] fork.
	self deny: (entered waitTimeoutSeconds: 10).
	process terminate.
	release signal.

	self assertHierarchyIsNotModified
]

{ #category : 'tests' }
ShInterruptedClassModificationTest >> testValueWrittenByTheCodeOfASlotIsKept [
	"Reading the slot of an instance writes in the ones that are copied already, in a slot that does not change"

	self buildHierarchyWhereReading: [ :instance |
		instances do: [ :each | each instVarNamed: #b put: (each instVarNamed: #b) + 1 ].
		7 ].
	instances do: [ :instance | instance instVarNamed: #b put: 0 ].

	self redefine: root slots: #( a b z ).

	instances do: [ :instance | self assert: (instance instVarNamed: #b) equals: 3 ].
	self assertHierarchyIsModified
]

{ #category : 'tests' }
ShInterruptedClassModificationTest >> testValueWrittenInAConvertedClassVariableFromTheCriticalSectionIsKept [
	"The class-side slot of the subclass is read again in the critical section, as it writes its own field the first time. Then it writes in a class variable of the root whose definition changes, after its value was read"

	| reads |
	self buildHierarchy.
	self redefine: root with: [ :builder |
		builder
			classSlots: { (#counter => ShActionSlot) };
			sharedVariables: #( Total ) ].
	reads := 0.
	(root class slotNamed: #counter) whenReadDo: [ :class |
		class name = subclassA name ifTrue: [
			reads := reads + 1.
			reads = 1 ifTrue: [ class instVarNamed: #counter put: 1 ].
			root writeClassVariableNamed: #Total value: reads ].
		7 ].

	self redefine: root with: [ :builder |
		builder
			slots: #( a b z );
			classSlots: #( counter );
			sharedVariables: { (#Total => InitializedClassVariable default: 1) } ].

	self assert: reads equals: 2.
	self assert: (root readClassVariableNamed: #Total) equals: 2.
	self assertHierarchyIsModified
]

{ #category : 'tests' }
ShInterruptedClassModificationTest >> testValueWrittenInAConvertedSlotIsKept [
	"The value of the slot changes after it was read, while the slot of the last instance waits: the first instances get another copy"

	| slot waited copies |
	self buildHierarchy.
	self createInstancesOfEachClass.
	waited := false.
	copies := OrderedCollection new.
	slot := #b => ShActionSlot.
	slot whenWrittenDo: [ :copy |
		copies add: copy.
		(copies size = 3 and: [ waited not ]) ifTrue: [
			| written |
			waited := true.
			written := Semaphore new.
			[
				instances do: [ :instance | instance instVarNamed: #b put: 5 ].
				written signal ] fork.
			written wait ] ].

	self redefine: root slots: {
		#a.
		slot.
		#z }.

	instances do: [ :instance | self assert: (instance instVarNamed: #b) equals: 5 ].
	self assert: copies size equals: 6.
	self assert: copies asIdentitySet size equals: 6.
	self assertHierarchyIsModified
]

{ #category : 'tests' }
ShInterruptedClassModificationTest >> testValuesOfTheClassSideWrittenByTheCodeOfASlotAreKept [
	"Reading a class-side slot writes in another one and in a class variable, which do not change"

	self buildHierarchy.
	self redefine: root with: [ :builder |
		builder
			classSlots: {
				#total.
				(#counter => ShActionSlot) };
			sharedVariables: #( Total ) ].
	root instVarNamed: #total put: 0.
	root writeClassVariableNamed: #Total value: 0.
	(root class slotNamed: #counter) whenReadDo: [ :class |
		root instVarNamed: #total put: 5.
		root writeClassVariableNamed: #Total value: 6.
		7 ].

	self redefine: root with: [ :builder |
		builder
			slots: #( a b z );
			classSlots: #( total counter ) ].

	self assert: (root instVarNamed: #counter) equals: 7.
	self assert: (root instVarNamed: #total) equals: 5.
	self assert: (root readClassVariableNamed: #Total) equals: 6.
	self assertHierarchyIsModified
]

{ #category : 'tests' }
ShInterruptedClassModificationTest >> testWarningIsHandledOnceForEachInstanceAtThePriorityOfTheCaller [
	"The critical section uses the values that resumed the warnings: it does not run the code of the slots again"

	| priorities value |
	self buildHierarchyWhereReading: [ :instance | Warning new signal ].
	priorities := OrderedCollection new.
	value := 0.

	[ self redefine: root slots: #( a b z ) ] on: Warning do: [ :warning |
		priorities add: Processor activeProcess priority.
		warning resume: (value := value + 1) ].

	self assert: priorities asArray equals: (Array new: 3 withAll: Processor activeProcess priority).
	self assertCollection: (instances collect: [ :instance | instance instVarNamed: #a ]) hasSameElements: #( 1 2 3 ).
	self assertHierarchyIsModified
]

{ #category : 'tests' }
ShInterruptedClassModificationTest >> testWarningOfAClassSideSlotIsHandledOnceAtThePriorityOfTheCaller [

	| priorities |
	self buildHierarchy.
	self redefine: root with: [ :builder | builder classSlots: { (#counter => ShActionSlot) } ].
	(root class slotNamed: #counter) whenReadDo: [ :class | Warning new signal ].
	priorities := OrderedCollection new.

	[
		self redefine: root with: [ :builder |
			builder
				slots: #( a b z );
				classSlots: #( first counter ) ] ] on: Warning do: [ :warning |
			priorities add: Processor activeProcess priority.
			warning resume: 7 ].

	"The class side of the subclasses inherits the slot"
	self assert: priorities asArray equals: (Array new: 3 withAll: Processor activeProcess priority).
	self assert: (root instVarNamed: #counter) equals: 7.
	self assertHierarchyIsModified
]
