Class {
	#name : 'ShTraitInstallerTest',
	#superclass : 'TraitAbstractTest',
	#category : 'Traits-Tests-ShiftClassInstaller',
	#package : 'Traits-Tests',
	#tag : 'ShiftClassInstaller'
}

{ #category : 'tests' }
ShTraitInstallerTest >> testAddingATraitToAClassHasRightProtocolsOnMetaclass [
	"Regression test. Some methods were copied on the method dic of a metaclass but the protocols were lost"

	| newClass |
	newClass := ShiftClassInstaller make: [ :builder |
		            builder
			            name: #SHClass;
			            package: self packageNameForTests ].

	newClass := ShiftClassInstaller make: [ :builder |
		            builder
			            name: #SHClass;
			            traits: { TMockTraitWithClassSide };
			            package: self packageNameForTests ].

	self assert: (newClass methods allSatisfy: [ :method | method protocol isNotNil ]).
	self assert: (newClass class methods allSatisfy: [ :method | method protocol isNotNil ]).
	self assert: (newClass class class methods allSatisfy: [ :method | method protocol isNotNil ])
]

{ #category : 'tests' }
ShTraitInstallerTest >> testCreatingFullTraitHasAllElements [

	| newClass |
	newClass := ShiftClassInstaller make: [ :builder |
		            builder
			            beTrait;
			            name: #TSHClass;
			            slots: { #a. #b };
			            traits: { TMockTraitWithClassSide };
			            tag: 'boring';
			            package: self packageNameForTests ].

	self assert: newClass name equals: #TSHClass.
	self assert: newClass slots size equals: 2.
	self assert: newClass slotNames equals: #( a b ).
	self assert: newClass traitComposition equals: { TMockTraitWithClassSide } asTraitComposition.
	self assert: newClass class traitComposition equals: { TMockTraitWithClassSide classSide } asTraitComposition.
	self assert: newClass package name equals: self packageNameForTests.
	self assert: newClass packageTag name equals: 'boring'
]

{ #category : 'tests' }
ShTraitInstallerTest >> testRemovingTraitCompositionOfAClassShouldUpdateItsMetaclass [

	| t1 newClass |
	t1 := ShiftClassInstaller make: [ :builder |
		      builder
			      name: #TShCITestClass;
			      beTrait;
			      package: self packageNameForTests ].
	newClass := ShiftClassInstaller make: [ :builder |
		            builder
			            name: #ShCITestClass;
			            traits: t1;
			            package: self packageNameForTests ].

	self assert: newClass class class equals: TraitedMetaclass.

	newClass := ShiftClassInstaller make: [ :builder |
		            builder
			            name: #ShCITestClass;
			            package: self packageNameForTests ].

	self assert: newClass class class equals: Metaclass
]

{ #category : 'tests' }
ShTraitInstallerTest >> testRemovingTraitCompositionOfAClassThroughAnUpdateShouldUpdateItsMetaclass [

	| t1 newClass |
	t1 := ShiftClassInstaller make: [ :builder |
		      builder
			      name: #TShCITestClass;
			      beTrait;
			      package: self packageNameForTests ].

	newClass := ShiftClassInstaller make: [ :builder |
		            builder
			            name: #ShCITestClass;
			            traits: t1;
			            package: self packageNameForTests ].

	self assert: newClass class class equals: TraitedMetaclass.

	newClass := ShiftClassInstaller update: newClass to: [ :builder | builder traits: {  } ].

	self assert: newClass class class equals: Metaclass
]
