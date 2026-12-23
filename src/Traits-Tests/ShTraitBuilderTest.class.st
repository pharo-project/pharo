Class {
	#name : 'ShTraitBuilderTest',
	#superclass : 'ShiftClassBuilderTest',
	#category : 'Traits-Tests-ShiftClassInstaller',
	#package : 'Traits-Tests',
	#tag : 'ShiftClassInstaller'
}

{ #category : 'tests' }
ShTraitBuilderTest >> testRemovingTraitCompositionOfAClassShouldUpdateItsMetaclass [

	| t1 newClass |
	t1 := (Trait << #TShCITestClass package: self packageNameForTest) install.

	newClass := ((Object << #ShCITestClass)
		             traits: t1;
		             package: self packageNameForTest) install.

	self assert: newClass class class equals: TraitedMetaclass.

	newClass := (Object << #ShCITestClass package: self packageNameForTest) install.

	self assert: newClass class class equals: Metaclass
]

{ #category : 'tests' }
ShTraitBuilderTest >> testSubtraitCanBeUsedByClassAndRedefined [

	| tSuper tSub newClass |
	tSuper := (Trait << #TShCITestSuper package: self packageNameForTest) install.
	tSub := (tSuper << #TShCITestSub package: self packageNameForTest) install.

	newClass := ((Object << #ShCITestSubtraitUser)
		             traits: { tSub };
		             package: self packageNameForTest) install.

	self assert: newClass class class equals: TraitedMetaclass.
	self assert: (newClass traitComposition traits includes: tSub).

	tSub := ((tSuper << #TShCITestSub)
		         slots: { #x };
		         package: self packageNameForTest) install.

	self assert: tSub class class equals: MetaclassForTraits.
	self assert: tSub slotNames equals: #( x )
]

{ #category : 'tests' }
ShTraitBuilderTest >> testSubtraitHasMetaclassForTraits [

	| tSuper tSub tSubSub |
	tSuper := (Trait << #TShCITestSuper package: self packageNameForTest) install.
	tSub := (tSuper << #TShCITestSub package: self packageNameForTest) install.
	tSubSub := (tSub << #TShCITestSubSub package: self packageNameForTest) install.

	self assert: tSuper class class equals: MetaclassForTraits.
	self assert: tSub class class equals: MetaclassForTraits.
	self assert: tSubSub class class equals: MetaclassForTraits.
	self assert: tSub isTrait.
	self assert: tSub class isTrait.
	self assert: tSubSub isTrait.
	self assert: tSubSub class isTrait
]
