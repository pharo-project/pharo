"
I check that `ClassInvariantChecker` finds nothing in consistent classes, and reports each invariant when a test breaks it by hand. A test that breaks an invariant restores it before it ends.

## Variables

### Instance variables

- **classFactory** (`ClassFactoryForTestCase`): creates the classes of a test and removes them in `tearDown`.
- **superclass** (`Class`): a class with the slots `a` and `b` and the class variable `Shared`.
- **subclass** (`Class`): a subclass of `superclass` with the slot `c` and the method `c`.
"
Class {
	#name : 'ClassInvariantCheckerTest',
	#superclass : 'TestCase',
	#instVars : [
		'classFactory',
		'superclass',
		'subclass'
	],
	#category : 'Shift-ClassBuilder-Tests-Invariants',
	#package : 'Shift-ClassBuilder-Tests',
	#tag : 'Invariants'
}

{ #category : 'helpers' }
ClassInvariantCheckerTest >> newTraitUser [
	"Answer a class that uses a trait with a slot and a method."

	| trait |
	trait := classFactory make: [ :builder |
		         builder
			         beTrait;
			         slots: #( traitSlot ) ].
	classFactory silentlyCompile: 'traitMethod ^ traitSlot' in: trait.
	^ classFactory make: [ :builder |
		  builder
			  superclass: subclass;
			  traitComposition: trait asTraitComposition ]
]

{ #category : 'running' }
ClassInvariantCheckerTest >> setUp [

	super setUp.
	classFactory := ClassFactoryForTestCase environment: self class environment.
	superclass := classFactory make: [ :builder |
		              builder
			              slots: #( a b );
			              sharedVariables: #( Shared ) ].
	subclass := classFactory make: [ :builder |
		            builder
			            superclass: superclass;
			            slots: #( c ) ].
	classFactory silentlyCompile: 'c ^ c' in: subclass
]

{ #category : 'running' }
ClassInvariantCheckerTest >> tearDown [

	classFactory cleanUp.
	super tearDown
]

{ #category : 'tests' }
ClassInvariantCheckerTest >> testAnonymousClassHasNoViolation [
	"An anonymous class is neither in the environment nor in the subclasses of its superclass."

	self assertEmpty: (ClassInvariantChecker violationsOf: { subclass newAnonymousSubclass })
]

{ #category : 'tests' }
ClassInvariantCheckerTest >> testClassVariableOwnedByAnotherClassIsReported [

	| variable |
	variable := superclass classVariableNamed: #Shared.
	variable owningClass: subclass.

	[ self assertCollection: (self violatedInvariantsOf: { superclass }) includesAll: #( classVariableOwner ) ] ensure: [ variable owningClass: superclass ]
]

{ #category : 'tests' }
ClassInvariantCheckerTest >> testConsistentClassesHaveNoViolation [

	self assertEmpty: (ClassInvariantChecker violationsOf: {
		 superclass.
		 subclass })
]

{ #category : 'tests' }
ClassInvariantCheckerTest >> testCopyOfTheSlotScopeOfTheSuperclassIsReported [
	"AbstractLayout>>#checkIntegrity accepts an equal copy: the installer gives the scope of the superclass itself."

	| scope |
	scope := subclass classLayout slotScope parentScope.
	subclass classLayout slotScope parentScope: scope copy.

	[ self assertCollection: (self violatedInvariantsOf: { subclass }) includesAll: #( layout ) ] ensure: [ subclass classLayout slotScope parentScope: scope ]
]

{ #category : 'tests' }
ClassInvariantCheckerTest >> testErrorWhileCheckingIsReported [
	"A broken class can make a check raise an error: it is reported, and the other checks go on."

	| classPool |
	classPool := superclass classPool.
	superclass classPool: 42.

	[ self assertCollection: (self violatedInvariantsOf: { superclass }) includesAll: #( checkFailed ) ] ensure: [ superclass classPool: classPool ]
]

{ #category : 'tests' }
ClassInvariantCheckerTest >> testFormatThatTheLayoutDoesNotGiveIsReported [
	"The class has no instance, so its format can be wrong for the time of the test."

	| format |
	format := subclass format.
	subclass setFormat: format + 1.

	[ self assertCollection: (self violatedInvariantsOf: { subclass }) includesAll: #( format ) ] ensure: [ subclass setFormat: format ]
]

{ #category : 'tests' }
ClassInvariantCheckerTest >> testMetaclassIsCheckedWithItsClass [
	"Given a metaclass, the checker checks its class, class side included. The checks of the links between classes make no sense for a metaclass."

	| method |
	self assertEmpty: (ClassInvariantChecker violationsOf: { subclass class }).

	classFactory silentlyCompile: 'classSideMethod ^ 42' in: subclass class.
	method := subclass class >> #classSideMethod.
	method selector: #anotherSelector.

	[ self assertCollection: (self violatedInvariantsOf: { subclass class }) includesAll: #( methodSelector ) ] ensure: [ method selector: #classSideMethod ]
]

{ #category : 'tests' }
ClassInvariantCheckerTest >> testMethodBoundToAnotherClassIsReported [

	| method binding |
	method := subclass >> #c.
	binding := method classBinding.
	method classBinding: superclass binding.

	[ self assertCollection: (self violatedInvariantsOf: { subclass }) includesAll: #( methodClass ) ] ensure: [ method classBinding: binding ]
]

{ #category : 'tests' }
ClassInvariantCheckerTest >> testMethodUnderAnotherSelectorIsReported [

	| method |
	method := subclass >> #c.
	method selector: #anotherSelector.

	[ self assertCollection: (self violatedInvariantsOf: { subclass }) includesAll: #( methodSelector ) ] ensure: [ method selector: #c ]
]

{ #category : 'tests' }
ClassInvariantCheckerTest >> testMissingTraitMethodIsReported [

	| user method |
	user := self newTraitUser.
	method := user >> #traitMethod.
	user methodDict removeKey: #traitMethod.

	[ self assertCollection: (self violatedInvariantsOf: { user }) includesAll: #( traitMethods ) ] ensure: [ user addSelectorSilently: #traitMethod withMethod: method ]
]

{ #category : 'tests' }
ClassInvariantCheckerTest >> testNameBoundToAnotherClassIsReported [

	self class environment at: subclass name put: superclass.

	[ self assertCollection: (self violatedInvariantsOf: { subclass }) includesAll: #( environmentBinding ) ] ensure: [ self class environment at: subclass name put: subclass ]
]

{ #category : 'tests' }
ClassInvariantCheckerTest >> testObsoleteClassIsReported [

	| removedClass |
	removedClass := classFactory make: [ :builder |  ].
	classFactory delete: removedClass.

	self assertCollection: (self violatedInvariantsOf: { removedClass }) includesAll: #( obsolescence )
]

{ #category : 'tests' }
ClassInvariantCheckerTest >> testSlotWithoutIndexHasNoViolation [
	"Only an IndexedSlot has an index. A virtual slot takes no field."

	| class |
	class := classFactory make: [ :builder |
		         builder slots: {
			         (#virtual => ComputedSlot with: #class).
			         #field } ].

	self assertEmpty: (ClassInvariantChecker violationsOf: { class })
]

{ #category : 'tests' }
ClassInvariantCheckerTest >> testSlotsShiftedTogetherAreReported [
	"PointerLayout>>#checkSlotIndices only compares consecutive slots: slots moved by the same offset pass it."

	| slotA slotB |
	slotA := superclass slotNamed: #a.
	slotB := superclass slotNamed: #b.
	slotA index: 2.
	slotB index: 3.

	[ self assertCollection: (self violatedInvariantsOf: { superclass }) includesAll: #( slotIndex ) ] ensure: [
		slotA index: 1.
		slotB index: 2 ]
]

{ #category : 'tests' }
ClassInvariantCheckerTest >> testSubclassListedTwiceIsReported [

	| subclasses |
	subclasses := superclass subclasses.
	superclass subclasses: subclasses , { subclass }.

	[ self assertCollection: (self violatedInvariantsOf: { subclass }) includesAll: #( superclassLink ) ] ensure: [ superclass subclasses: subclasses ]
]

{ #category : 'tests' }
ClassInvariantCheckerTest >> testSubclassMissingFromItsSuperclassIsReported [

	superclass removeSubclass: subclass.

	[ self assertCollection: (self violatedInvariantsOf: { subclass }) includesAll: #( superclassLink ) ] ensure: [ superclass addSubclass: subclass ]
]

{ #category : 'tests' }
ClassInvariantCheckerTest >> testSubclassWithAnotherSuperclassIsReported [

	| otherClass subclasses |
	otherClass := classFactory make: [ :builder | builder ].
	subclasses := subclass subclasses.
	subclass subclasses: { otherClass }.

	[ self assertCollection: (self violatedInvariantsOf: { subclass }) includesAll: #( subclassLink ) ] ensure: [ subclass subclasses: subclasses ]
]

{ #category : 'tests' }
ClassInvariantCheckerTest >> testTraitAndItsUserHaveNoViolation [

	| user |
	user := self newTraitUser.

	self assertEmpty: (ClassInvariantChecker violationsOf: {
		 user.
		 user traits first })
]

{ #category : 'tests' }
ClassInvariantCheckerTest >> testUserMissingFromItsTraitIsReported [

	| user trait |
	user := self newTraitUser.
	trait := user traits first.
	trait removeUser: user.

	[ self assertCollection: (self violatedInvariantsOf: { user }) includesAll: #( traitUsers ) ] ensure: [ trait addUser: user ]
]

{ #category : 'helpers' }
ClassInvariantCheckerTest >> violatedInvariantsOf: aCollection [

	^ (ClassInvariantChecker violationsOf: aCollection) collect: [ :violation | violation invariant ]
]
