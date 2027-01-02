"
I test `Object>>explicitRequirement`, which is deprecated. Remove me with it
"
Class {
	#name : 'ExplicitRequirementTest',
	#superclass : 'TraitTestCase',
	#category : 'Deprecated13-Kernel-Tests',
	#package : 'Deprecated13-Kernel-Tests'
}

{ #category : 'tests' }
ExplicitRequirementTest >> testExplicitRequirement [
	self t1 compile: 'm self explicitRequirement'.
	self t2 compile: 'm ^true'.
	self deny: self t4 >> #m identicalTo: self t2 >> #m.
	self assert: self c2 new m.
	self t2 removeSelector: #m.
	self deny: self t5 >> #m identicalTo: self t1 >> #m.
	self should: [ self c2 new m ] raise: Error
]

{ #category : 'tests' }
ExplicitRequirementTest >> testExplicitRequirementDoesNotTakePrecedenceEvenWhenAddingTraits [
	"Make sure that an explicitRequirement method from a trait does not take precedence over a superclass implementation, even if he trait is created later."

	| tempClass tempTrait |
	self c9 compile: 'm ^100'.
	tempTrait := self newTrait: #TTempTrait traits: {  }.
	tempTrait compile: 'm ^self explicitRequirement.'.
	tempClass := self newClass: #TempClass superclass: self c9 traits: { tempTrait }.
	self assert: tempClass new m equals: 100
]

{ #category : 'tests' }
ExplicitRequirementTest >> testExplicitRequirementDoesNotTakePrecedenceInDeepHierarchy [
	"Make sure that an explicitRequirement method from a trait does not take precedence over a superclass implementation, even if the superclass implementation is not just in the direct superclass."

	"C9 inherits from Object. C10 inherits from C9. C11 inherits from C10. Each Ci uses the trait Ti."

	self t9 compile: 'm ^self explicitRequirement'.
	self should: [ self c11 new m ] raise: Error.
	self t7 compile: 'm ^2'.
	self c9 new m.
	self c10 new m.
	self c11 new m.
	self assert: self c9 new m equals: 2.
	self assert: self c10 new m equals: 2.
	self assert: self c11 new m equals: 2
]

{ #category : 'tests' }
ExplicitRequirementTest >> testExplicitRequirementInClassAlwaysTakesPrecedence [
	"If i create an explicit requirement method on a class, and the superclass already have the method (non explicit requirement), the class should raise an exception"

	self c10 compile: 'm ^111'.
	self c11 compile: 'm ^self explicitRequirement'.
	self assert: self c11 new m equals: 111
]

{ #category : 'tests' }
ExplicitRequirementTest >> testExplicitRequirementTakesPrecedenceOverTraitImplementation [

	"If I create an explicit requirement method on a trait, the method has to be explicit requirement "
	self t10 compile: 'm ^11'.
	self t9 compile: 'm ^self explicitRequirement'.

	self should: [ self c11 new m ] raise: Error.

	"If I create an explicit requirement method on a class, and the superclass already have the method (non explicit requirement), the class execute what is in the superclass"
	self c10 compile: 'm ^111'.
	self c11 compile: 'm ^self explicitRequirement'.
	self assert: self c11 new m equals: 111
]

{ #category : 'tests' }
ExplicitRequirementTest >> testExplicitRequirementWithSuperclassImplementation [
	"Make sure that an explicitRequirement method from a trait does not take precedence over a superclass implementation."

	self t8 compile: 'm ^self explicitRequirement'.
	self should: [ self c10 new m ] raise: Error.
	self c9 compile: 'm ^123'.
	self assert: self c10 new m equals: 123.
	self c9 removeSelector: #m.
	self t8 removeSelector: #m.	"The previous is still true even if we compile the superclass method before the trait method."
	self c9 compile: 'm ^123'.
	self t8 compile: 'm ^self explicitRequirement'.
	self c10 new m.
	self c9 removeSelector: #m.
	self should: [ self c10 new m ] raise: Error.
	self t8 removeSelector: #m
]

{ #category : 'tests' }
ExplicitRequirementTest >> testExplicitRequirementWithSuperclassImplementationAndAnotherTrait [
	"Make sure that an explicitRequirement method from a trait does not take precedence over a superclass implementation."

	"The previous should still be true even in the presence of a superclass importing another explicitRequirement method."

	"C9 inherits from Object. C10 inherits from C9. C11 inherits from C10. Each Ci uses the trait Ti."

	self t8 compile: 'm ^self explicitRequirement'.
	self t9 compile: 'm ^self explicitRequirement'.
	self should: [ self c10 new m ] raise: Error.
	self should: [ self c11 new m ] raise: Error.
	self t7 compile: 'm ^2'.
	self assert: self c9 new m equals: 2.
	self assert: self c10 new m equals: 2.
	self assert: self c11 new m equals: 2
]

{ #category : 'tests' }
ExplicitRequirementTest >> testExplicitRequirementWithSuperclassImplementatiosAlwaysReturnsTheCorrectValue [
	"Make sure that an explicitRequirement method from a trait that is overrided by a method on a superclass always returns the value from the class defined method, even when an explict return from the trait defined method is missing."

	"C9 inherits from Object. C10 inherits from C9.  Each Ci uses the trait Ti."


	<ignoreNotImplementedSelectors: #(m1 m2)>
	self t8 compile: 'm1 ^self explicitRequirement'.
	self t8 compile: 'm2 self explicitRequirement'.
	self t7 compile: 'm1 ^2'.
	self t7 compile: 'm2 ^2'.

	self assert: self c10 new m1 equals: 2.
	self assert: self c10 new m2 equals: 2
]
