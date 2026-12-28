"
I check the structural invariants that the class installer must keep: the ones that tie a class to its superclass, subclasses, metaclass, environment, layout, methods, class variables and traits. I answer the broken ones as `ClassInvariantViolation` objects, and I change nothing.

The tests of the class installer use me to assert that a modification, even a failed one, leaves the classes consistent: `ClassInvariantChecker violationsOf: aCollectionOfClasses` answers an empty collection when every invariant holds.

## Invariants

- `#superclassLink`: the superclass lists the class once among its subclasses (an anonymous class is not listed).
- `#subclassLink`: every subclass has the class as superclass.
- `#metaclassLink`: the metaclass belongs to the class, and inherits from the metaclass of the superclass (from `Class` for a root class).
- `#environmentBinding`: the environment binds the name of the class to the class (not checked for an anonymous class).
- `#obsolescence`: the class, its superclass, its subclasses and its shared pools are not obsolete.
- `#layout`: the layout belongs to the class, passes `AbstractLayout>>#checkIntegrity`, and its slot scope extends the slot scope of the superclass (the same object, as the installer leaves it).
- `#slotIndex`: the slots that take fields have the indexes 1, 2, 3 and so on, in the order of the layout, up to the instance size.
- `#format`: the format of the class is the one its layout computes.
- `#methodClass`, `#methodSelector`: each method of the method dictionary answers the class and the selector it is installed under.
- `#classVariableOwner`: the class owns its class variables.
- `#traitUsers`: the traits of a composition list the class among their users, and the users of a trait use it.
- `#traitMethods`: the method dictionary has every selector of the trait composition.
- `#checkFailed`: a check raised an error. I report it instead of raising, so that one broken class does not hide the others.

I check the class side of each class too, except for the links between classes, which the instance side covers. Given a metaclass, I check its class, once.

## Variables

### Instance variables

- **violations** (`OrderedCollection` of `ClassInvariantViolation`): the violations found by the current check.
"
Class {
	#name : 'ClassInvariantChecker',
	#superclass : 'Object',
	#instVars : [
		'violations'
	],
	#category : 'Shift-ClassBuilder-Tests-Invariants',
	#package : 'Shift-ClassBuilder-Tests',
	#tag : 'Invariants'
}

{ #category : 'checking' }
ClassInvariantChecker class >> violationsOf: aCollection [
	"Answer the invariants that the classes and traits of aCollection, or their metaclasses, break. Answer an empty collection when every invariant holds."

	^ self new violationsOf: aCollection
]

{ #category : 'private' }
ClassInvariantChecker >> check: aClass with: aBlock [

	aBlock on: Error do: [ :error | self report: aClass invariant: #checkFailed description: 'the check raised ' , error description ]
]

{ #category : 'checking' }
ClassInvariantChecker >> checkClass: aClass [
	"aClass is a class or a trait. Each check is protected, so that an error in one does not stop the others."

	{
		[ self checkHierarchyOf: aClass ].
		[ self checkEnvironmentOf: aClass ].
		[ self checkLayoutOf: aClass ].
		[ self checkLayoutOf: aClass class ].
		[ self checkMethodsOf: aClass ].
		[ self checkMethodsOf: aClass class ].
		[ self checkClassVariablesOf: aClass ].
		[ self checkTraitsOf: aClass ].
		[ self checkTraitsOf: aClass class ] } do: [ :check | self check: aClass with: check ]
]

{ #category : 'checking' }
ClassInvariantChecker >> checkClassVariablesOf: aClass [

	aClass classVariables do: [ :variable |
		variable owningClass == aClass ifFalse: [
			self report: aClass invariant: #classVariableOwner description: ('the class variable {1} is owned by {2}' format: {
				 variable name.
				 variable owningClass printString }) ] ]
]

{ #category : 'checking' }
ClassInvariantChecker >> checkEnvironmentBindingOf: aClass [

	| boundClass |
	aClass isAnonymous ifTrue: [ ^ self ].
	boundClass := aClass environment at: aClass name ifAbsent: [ nil ].
	boundClass == aClass ifFalse: [
		self report: aClass invariant: #environmentBinding description: ('the environment binds {1} to {2}' format: {
			 aClass name.
			 boundClass printString }) ]
]

{ #category : 'checking' }
ClassInvariantChecker >> checkEnvironmentOf: aClass [

	aClass isObsolete ifTrue: [ self report: aClass invariant: #obsolescence description: 'the class is obsolete' ] ifFalse: [ self checkEnvironmentBindingOf: aClass ].
	(aClass superclass isNotNil and: [ aClass superclass isObsolete ]) ifTrue: [
		self report: aClass invariant: #obsolescence description: ('the superclass {1} is obsolete' format: { aClass superclass printString }) ].
	aClass subclasses
		select: [ :subclass | subclass isObsolete ]
		thenDo: [ :subclass | self report: aClass invariant: #obsolescence description: ('the subclass {1} is obsolete' format: { subclass printString }) ].
	aClass sharedPools select: [ :pool | pool isObsolete ] thenDo: [ :pool | self report: aClass invariant: #obsolescence description: ('the shared pool {1} is obsolete' format: { pool printString }) ]
]

{ #category : 'checking' }
ClassInvariantChecker >> checkHierarchyOf: aClass [
	"A trait has no superclass and no subclass: only its metaclass is checked."

	aClass class instanceSide == aClass ifFalse: [ self report: aClass invariant: #metaclassLink description: ('the metaclass belongs to {1}' format: { aClass class instanceSide printString }) ].
	aClass isTrait ifTrue: [ ^ self ].
	self checkSuperclassOf: aClass.
	aClass subclasses do: [ :subclass |
		subclass superclass == aClass ifFalse: [
			self report: aClass invariant: #subclassLink description: ('the subclass {1} has {2} as superclass' format: {
				 subclass printString.
				 subclass superclass printString }) ] ]
]

{ #category : 'checking' }
ClassInvariantChecker >> checkLayoutOf: aBehavior [
	"aBehavior is a class, a metaclass or a trait."

	| layout |
	layout := aBehavior classLayout.
	layout host == aBehavior ifFalse: [ self report: aBehavior invariant: #layout description: ('the layout belongs to {1}' format: { layout host printString }) ].
	aBehavior format = layout format ifFalse: [
		self report: aBehavior invariant: #format description: ('the format {1} differs from the format {2} of the layout' format: {
			 aBehavior format printStringHex.
			 layout format printStringHex }) ].
	[ layout checkIntegrity ]
		on: AssertionFailure , DuplicatedSlotName
		do: [ :failure | self report: aBehavior invariant: #layout description: 'the layout fails AbstractLayout>>#checkIntegrity: ' , failure messageText ].
	self checkSlotIndicesOf: aBehavior.
	self checkSlotScopeOf: aBehavior
]

{ #category : 'checking' }
ClassInvariantChecker >> checkMethodsOf: aBehavior [

	aBehavior selectorsAndMethodsDo: [ :selector :method |
		method methodClass == aBehavior ifFalse: [
			self report: aBehavior invariant: #methodClass description: ('the method {1} answers {2} as its class' format: {
				 selector printString.
				 method methodClass printString }) ].
		method selector == selector ifFalse: [
			self report: aBehavior invariant: #methodSelector description: ('the method under {1} answers {2} as its selector' format: {
				 selector printString.
				 method selector printString }) ] ]
]

{ #category : 'checking' }
ClassInvariantChecker >> checkSlotIndicesOf: aBehavior [
	"The slots that take fields hold the fixed fields of the instances in order, from 1 to the instance size. PointerLayout>>#checkSlotIndices only compares consecutive slots: it misses slots shifted together."

	| fieldCount |
	fieldCount := 0.
	aBehavior classLayout allSlots reject: [ :slot | slot isVirtual ] thenDo: [ :slot |
		slot index = (fieldCount + 1) ifFalse: [
			self report: aBehavior invariant: #slotIndex description: ('the slot {1} has the index {2} instead of {3}' format: {
				 slot name.
				 slot index printString.
				 (fieldCount + 1) printString }) ].
		fieldCount := fieldCount + slot size ].
	fieldCount = aBehavior instSize ifFalse: [
		self report: aBehavior invariant: #slotIndex description: ('the slots take {1} fields, the instances have {2}' format: {
			 fieldCount printString.
			 aBehavior instSize printString }) ]
]

{ #category : 'checking' }
ClassInvariantChecker >> checkSlotScopeOf: aBehavior [
	"A class has the slot scope of its superclass as parent scope: the class builder gives it the scope of the new superclass, the class modification builds the subclasses after it. AbstractLayout>>#checkIntegrity compares the scopes with =, which an old copy of the scope of the superclass passes."

	| scope superclassScope |
	aBehavior superclass ifNil: [ ^ self ].
	scope := aBehavior classLayout slotScope.
	scope ifEmpty: [ ^ self ].
	superclassScope := aBehavior superclass classLayout slotScope.
	scope parentScope == superclassScope ifFalse: [
		self report: aBehavior invariant: #layout description: ('the slot scope does not extend the slot scope of the superclass {1}' format: { aBehavior superclass printString }) ]
]

{ #category : 'checking' }
ClassInvariantChecker >> checkSuperclass: aSuperclass listsOnce: aClass [

	| occurrences |
	occurrences := aSuperclass subclasses count: [ :subclass | subclass == aClass ].
	occurrences = 1 ifFalse: [
		self report: aClass invariant: #superclassLink description: ('the superclass {1} lists the class {2} times among its subclasses' format: {
			 aSuperclass printString.
			 occurrences printString }) ]
]

{ #category : 'checking' }
ClassInvariantChecker >> checkSuperclassOf: aClass [

	aClass superclass
		ifNil: [
			aClass class superclass == Class ifFalse: [
				self report: aClass invariant: #metaclassLink description: ('the metaclass of a root class inherits from {1} instead of Class' format: { aClass class superclass printString }) ] ]
		ifNotNil: [ :superclass | "An anonymous class is not in the subclasses of its superclass."
			aClass isAnonymous ifFalse: [ self checkSuperclass: superclass listsOnce: aClass ].
			aClass class superclass == superclass class ifFalse: [
				self report: aClass invariant: #metaclassLink description: ('the metaclass inherits from {1} instead of the metaclass of {2}' format: {
					 aClass class superclass printString.
					 superclass printString }) ] ]
]

{ #category : 'checking' }
ClassInvariantChecker >> checkTraitsOf: aBehavior [
	"aBehavior is a class, a metaclass, a trait or the class side of a trait."

	aBehavior traits do: [ :trait |
		(trait users identityIncludes: aBehavior) ifFalse: [ self report: aBehavior invariant: #traitUsers description: ('the trait {1} does not list it among its users' format: { trait printString }) ] ].
	aBehavior isTrait ifTrue: [
		aBehavior users do: [ :user |
			(user traits identityIncludes: aBehavior) ifFalse: [ self report: aBehavior invariant: #traitUsers description: ('the user {1} does not use it' format: { user printString }) ] ] ].
	aBehavior hasTraitComposition ifFalse: [ ^ self ].
	aBehavior traitComposition selectors do: [ :selector |
		(aBehavior includesSelector: selector) ifFalse: [
			self report: aBehavior invariant: #traitMethods description: ('the method {1} of the trait composition is missing' format: { selector printString }) ] ]
]

{ #category : 'private' }
ClassInvariantChecker >> report: aBehavior invariant: aSymbol description: aString [

	violations add: (ClassInvariantViolation behavior: aBehavior invariant: aSymbol description: aString)
]

{ #category : 'checking' }
ClassInvariantChecker >> violationsOf: aCollection [
	"Answer the invariants that the classes and traits of aCollection, or their metaclasses, break. I check a metaclass of aCollection with its class."

	violations := OrderedCollection new.
	(aCollection collect: [ :behavior | behavior instanceSide ]) asIdentitySet do: [ :class | self checkClass: class ].
	^ violations
]
