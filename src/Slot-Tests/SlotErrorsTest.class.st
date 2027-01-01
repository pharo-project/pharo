Class {
	#name : 'SlotErrorsTest',
	#superclass : 'SlotSilentTest',
	#category : 'Slot-Tests-ClassBuilder',
	#package : 'Slot-Tests',
	#tag : 'ClassBuilder'
}

{ #category : 'helpers' }
SlotErrorsTest >> assertInvalidClassName: aName [

	self should: [
		self make: [ :builder |
			builder name: aName ] ]
		raise: InvalidGlobalName
]

{ #category : 'tests' }
SlotErrorsTest >> testCannotBeRecompiled [
	| superclass |
	<expectedFailure>
	superclass := self make: [ :builder |
		builder
			superclass: Object;
			name: self aClassName ].

	self make: [ :builder |
		builder
			superclass: superclass;
			name: self anotherClassName ].

	self
		should: [
			self make: [ :builder |
				builder
					layoutClass: VariableLayout;
					name: self aClassName ] ]
		raise: Error
		description: 'Old class builder raises: X cannot be recompiled'
]

{ #category : 'tests' }
SlotErrorsTest >> testClassNameMustBeCapitalized [

	self assertInvalidClassName: #aNotCapitalizedClassName
]

{ #category : 'tests' }
SlotErrorsTest >> testClassNameMustBeSymbol [

	self assertInvalidClassName: 1
]

{ #category : 'tests' }
SlotErrorsTest >> testClassNameWithInvalidCharacter [

	self assertInvalidClassName: #'Invalid-ClassName'
]

{ #category : 'tests' }
SlotErrorsTest >> testClassSlotDuplicationConflict [

	aClass := self make: [ :builder |
		builder classSlots: { #a } ].

	self should: [
		self make: [ :builder |
			builder
				superclass: aClass;
				name: self anotherClassName;
				classSlots: { #a } ] ]
		raise: DuplicatedSlotName
]

{ #category : 'tests' }
SlotErrorsTest >> testDangerousClassesConditions [

	| specialObjectsArrayItem |

	specialObjectsArrayItem := (Smalltalk specialObjectsArray select: [ :x | x isClass ]) anyOne name.

	self assert: (DangerousClassNotifier shouldNotBeRedefined: #ProtoObject).
	self assert: (DangerousClassNotifier shouldNotBeRedefined: specialObjectsArrayItem)
]

{ #category : 'tests' }
SlotErrorsTest >> testDangerousClassesEnabling [

	| savedExistingSystemSetting myExpectedError |

	savedExistingSystemSetting := DangerousClassNotifier enabled.

	DangerousClassNotifier disable.
	self assert: DangerousClassNotifier enabled not.
	DangerousClassNotifier disableDuring: [
      self assert: DangerousClassNotifier enabled not].
	self assert: DangerousClassNotifier enabled not.

	DangerousClassNotifier enable.
	self assert: DangerousClassNotifier enabled.
	DangerousClassNotifier disableDuring: [
      self assert: DangerousClassNotifier enabled not].
	self assert: DangerousClassNotifier enabled.

	DangerousClassNotifier enable.
	DangerousClassNotifier disableDuring: [
		self deny: (DangerousClassNotifier check: #CompiledMethod)].
	myExpectedError := false.
	[ DangerousClassNotifier check: #CompiledMethod ] on: Warning do: [ myExpectedError := true  ].
	self assert: myExpectedError.

	savedExistingSystemSetting
		ifTrue: [ DangerousClassNotifier enable ]
		ifFalse: [ DangerousClassNotifier disable ].
	self assert: DangerousClassNotifier enabled equals: savedExistingSystemSetting
]

{ #category : 'tests' }
SlotErrorsTest >> testDirectCircularHierarchyError [
	"Tests an error is raised when trying to create a hierarchy A<-A"

	| classA |
	classA := self make: [ :builder |
			builder
				superclass: Object;
				name: self aClassName ].

	self should: [
		self make: [ :builder |
			builder
				superclass: classA;
				name: self aClassName ] ]
		raise: CircularHierarchyError
]

{ #category : 'tests' }
SlotErrorsTest >> testIndirectCircularHierarchyError [
	"Tests an error is raised when trying to create a hierarchy A<-B<-A"

	| classA classB |
	classA := self make: [ :builder |
			builder
				superclass: Object;
				name: self aClassName ].

	classB := self make: [ :builder |
			builder
				superclass: classA;
				name: self anotherClassName ].

	self should: [
		self make: [ :builder |
			builder
				superclass: classB;
				name: self aClassName ] ]
		raise: CircularHierarchyError
]

{ #category : 'tests' }
SlotErrorsTest >> testSlotDuplicationConflict [

	aClass := self make: [ :builder |
		builder slots: { #a } ].

	self should: [
		self make: [ :builder |
			builder
				superclass: aClass;
				name: self anotherClassName;
				slots: { #a } ] ]
		raise: DuplicatedSlotName
]

{ #category : 'tests' }
SlotErrorsTest >> testUndeclareClassSlotFixWhenDefaultValueCanBeComputed [
	"The slot is loaded, but the class of its default value is not"

	| siblings |
	aClass := self make: [ :builder |
		          builder classSlots:
			          { (UndefinedSlot fromAST: (OCParser parseExpression:
				            '#a => InitializedSlot default: [ (Object environment at: #' , self anotherClassName , ') new ]')) } ].
	siblings := aClass superclass subclasses asBag.

	self assert: ((aClass class slotNamed: #a) read: aClass) equals: nil.
	self assert: (aClass class slotNamed: #a) class equals: UndefinedSlot.
	self assert: aClass superclass subclasses asBag equals: siblings.

	anotherClass := self make: [ :builder | builder name: self anotherClassName ].

	self assert: ((aClass class slotNamed: #a) read: aClass) equals: nil.
	self assert: (aClass class slotNamed: #a) class equals: InitializedSlot
]

{ #category : 'tests' }
SlotErrorsTest >> testUndeclareSlot [
	| slot instance |

	aClass := self make: [ :builder |
		builder slots: { UndefinedSlot named: #a ast: ((OCParser parseExpression: '#a => MySlot') doSemanticAnalysis;yourself) } ].

	slot := aClass slotNamed: #a.

	self assert: slot class equals: UndefinedSlot.
	self assert: slot name equals: #a.
	self assert: slot slotClassName equals: #MySlot.

	instance := aClass new.

	self assert: (slot read: instance) equals: nil.
	slot write: 1 to: instance.
	self assert: (slot read: instance) equals: nil
]

{ #category : 'tests' }
SlotErrorsTest >> testUndeclareSlotFixKeepsClassesInstalledMeanwhile [
	"The slot installs another class while the class is rebuilt"

	| instance |
	aClass := self make: [ :builder |
		          builder slots:
			          { (UndefinedSlot fromAST: (OCParser parseExpression: '#a => ' , self anotherClassName , ' default: [ (Object << #'
				            , self yetAnotherClassName , ' package: #''' , self slotTestPackageName , ''') install ]')) } ].
	instance := aClass new.
	self make: [ :builder |
		builder
			name: self anotherClassName;
			superclass: InitializedSlot ].

	(aClass slotNamed: #a) read: instance.

	self assert: (aClass slotNamed: #a) class name equals: self anotherClassName.
	self assert: (Object subclasses includes: (self class environment at: self yetAnotherClassName))
]

{ #category : 'tests' }
SlotErrorsTest >> testUndeclareSlotFixWhenParameterIsLoaded [
	"The class of the slot is loaded before the class its parameter refers to"

	| instance |
	aClass := self make: [ :builder |
		          builder slots:
			          { (UndefinedSlot fromAST:
				           (OCParser parseExpression: '#a => InitializedSlot default: [ ' , self anotherClassName , ' ]')) } ].

	instance := aClass new.
	self assert: ((aClass slotNamed: #a) read: instance) equals: nil.
	self assert: (aClass slotNamed: #a) class equals: UndefinedSlot.

	anotherClass := self make: [ :builder | builder name: self anotherClassName ].

	self assert: ((aClass slotNamed: #a) read: instance) equals: nil.
	self assert: (aClass slotNamed: #a) class equals: InitializedSlot.
	self assert: ((aClass slotNamed: #a) read: aClass new) equals: anotherClass
]

{ #category : 'tests' }
SlotErrorsTest >> testUndeclareSlotFixWhenSlotIsLoaded [
	| slot instance mySlot |

	aClass := self make: [ :builder |
		builder slots: { UndefinedSlot named: #a ast: ((OCParser parseExpression: '#a => ', self anotherClassName) doSemanticAnalysis;yourself) } ].

	slot := aClass slotNamed: #a.

	self assert: slot class equals: UndefinedSlot.
	self assert: slot name equals: #a.
	self assert: slot slotClassName equals: self anotherClassName.

	instance := aClass new.

	self assert: (slot read: instance) equals: nil.
	slot write: 1 to: instance.
	self assert: (slot read: instance) equals: nil.

	self class classInstaller make: [ :aClassBuilder |
		aClassBuilder
			name: self anotherClassName;
			superclass: PropertySlot;
			package: self slotTestPackageName ].

	self assert: (slot read: instance) equals: nil.

	mySlot := aClass slotNamed: #a.

	self assert: mySlot name equals: #a.

	self assert: (mySlot read: instance) equals: nil.
	mySlot write: 1 to: instance.
	self assert: (mySlot read: instance) equals: 1
]

{ #category : 'tests' }
SlotErrorsTest >> testUndeclareSlotsFixWhenDefaultValuesCanBeComputed [
	"The slots are loaded, but the class of their default values is not"

	| instance siblings unrelatedClass |
	aClass := self make: [ :builder |
		          builder slots: (#( a b ) collect: [ :name |
				           UndefinedSlot fromAST: (OCParser parseExpression:
						            '#' , name , ' => InitializedSlot default: [ (Object environment at: #' , self anotherClassName , ') new ]') ]) ].
	unrelatedClass := self make: [ :builder | builder name: self yetAnotherClassName ].
	siblings := aClass superclass subclasses asBag.

	instance := aClass new.
	self assert: ((aClass slotNamed: #a) read: instance) equals: nil.
	self assert: (aClass slotNamed: #a) class equals: UndefinedSlot.
	self assert: aClass superclass subclasses asBag equals: siblings.

	"the number of classes stays the same"
	anotherClass := self make: [ :builder | builder name: self anotherClassName ].
	unrelatedClass removeFromSystem.

	self assert: ((aClass slotNamed: #a) read: instance) equals: nil.
	self assert: (aClass slots collect: [ :slot | slot class ]) equals: { InitializedSlot. InitializedSlot }.
	self assert: ((aClass slotNamed: #b) read: aClass new) class equals: anotherClass.
	self assert: (aClass superclass subclasses occurrencesOf: aClass) equals: 1
]

{ #category : 'tests' }
SlotErrorsTest >> testUndeclareSlotsWithParametersFixWhenAllSlotsAreLoaded [
	"The class definition can only be evaluated when the classes of both slots are loaded"

	| instance |
	aClass := self make: [ :builder |
		          builder slots: {
			          (UndefinedSlot fromAST: (OCParser parseExpression: '#a => ' , self anotherClassName , ' default: 1')).
			          (UndefinedSlot fromAST: (OCParser parseExpression: '#b => ' , self yetAnotherClassName , ' default: 2; yourself')) } ].

	self make: [ :builder |
		builder
			name: self anotherClassName;
			superclass: InitializedSlot ].

	instance := aClass new.
	self assert: ((aClass slotNamed: #a) read: instance) equals: nil.
	self assert: (aClass slotNamed: #a) class equals: UndefinedSlot.

	self make: [ :builder |
		builder
			name: self yetAnotherClassName;
			superclass: InitializedSlot ].

	self assert: ((aClass slotNamed: #a) read: instance) equals: nil.
	self assert: (aClass slots collect: [ :slot | slot class name ]) equals: {
		self anotherClassName.
		self yetAnotherClassName }.

	instance := aClass new.
	self assert: ((aClass slotNamed: #a) read: instance) equals: 1.
	self assert: ((aClass slotNamed: #b) read: instance) equals: 2
]
