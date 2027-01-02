Class {
	#name : 'ShTraitBuilderTest',
	#superclass : 'TraitAbstractTest',
	#category : 'Traits-Tests-ShiftClassInstaller',
	#package : 'Traits-Tests',
	#tag : 'ShiftClassInstaller'
}

{ #category : 'tests' }
ShTraitBuilderTest >> testRemovingTraitCompositionOfAClassShouldUpdateItsMetaclass [

	| t1 newClass |
	t1 := (Trait << #TShCITestClass package: self packageNameForTests) install.

	newClass := ((Object << #ShCITestClass)
		             traits: t1;
		             package: self packageNameForTests) install.

	self assert: newClass class class equals: TraitedMetaclass.

	newClass := (Object << #ShCITestClass package: self packageNameForTests) install.

	self assert: newClass class class equals: Metaclass
]

{ #category : 'tests' }
ShTraitBuilderTest >> testSubtraitCanBeUsedByClassAndRedefined [

	| tSuper tSub newClass |
	tSuper := (Trait << #TShCITestSuper package: self packageNameForTests) install.
	tSub := (tSuper << #TShCITestSub package: self packageNameForTests) install.

	newClass := ((Object << #ShCITestSubtraitUser)
		             traits: { tSub };
		             package: self packageNameForTests) install.

	self assert: newClass class class equals: TraitedMetaclass.
	self assert: (newClass traitComposition traits includes: tSub).

	tSub := ((tSuper << #TShCITestSub)
		         slots: { #x };
		         package: self packageNameForTests) install.

	self assert: tSub class class equals: MetaclassForTraits.
	self assert: tSub slotNames equals: #( x )
]

{ #category : 'tests' }
ShTraitBuilderTest >> testSubtraitHasMetaclassForTraits [

	| tSuper tSub tSubSub |
	tSuper := (Trait << #TShCITestSuper package: self packageNameForTests) install.
	tSub := (tSuper << #TShCITestSub package: self packageNameForTests) install.
	tSubSub := (tSub << #TShCITestSubSub package: self packageNameForTests) install.

	self assert: tSuper class class equals: MetaclassForTraits.
	self assert: tSub class class equals: MetaclassForTraits.
	self assert: tSubSub class class equals: MetaclassForTraits.
	self assert: tSub isTrait.
	self assert: tSub class isTrait.
	self assert: tSubSub isTrait.
	self assert: tSubSub class isTrait
]
