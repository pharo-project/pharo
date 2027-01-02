Class {
	#name : 'TraitFluidClassDefinitionPrinterTest',
	#superclass : 'TraitCommonClassDefinitionPrinterTest',
	#category : 'Traits-Tests',
	#package : 'Traits-Tests'
}

{ #category : 'helpers' }
TraitFluidClassDefinitionPrinterTest >> expandedForClass: aClass [

	^ aClass expandedDefinitionStringFor: (FluidClassDefinitionPrinter for: aClass)
]

{ #category : 'helpers' }
TraitFluidClassDefinitionPrinterTest >> forClass: aClass [
	^ (FluidClassDefinitionPrinter for: aClass) definitionString
]

{ #category : 'tests - traits' }
TraitFluidClassDefinitionPrinterTest >> testClassSideOfClassWithTrait [

	self
		assert: (self forClass: MockSubclassWithTrait class)
		equals: 'MockClassWithTraitAndSlots class << MockSubclassWithTrait class
	traits: {TMockTraitUser classTrait}'
]

{ #category : 'tests - metaclasses' }
TraitFluidClassDefinitionPrinterTest >> testClassSideDoesNotShowPackage [

	self assert: (self forClass: MOPTraitTest class) equals: 'TestCase class << MOPTraitTest class'
]

{ #category : 'tests - template' }
TraitFluidClassDefinitionPrinterTest >> testCompactTraitFullTemplate [

	self assert: (FluidClassDefinitionPrinter new compactTraitDefinitionTemplateInPackage: 'Traits' tag: #Basic) equals: 'Trait << #TMyTrait
	traits: {};
	slots: {};
	tag: #Basic;
	package: ''Traits'''
]

{ #category : 'tests - traits' }
TraitFluidClassDefinitionPrinterTest >> testComplexTrait [

	self assert: (self forClass: MOPTestClassD) equals: 'Object << #MOPTestClassD
	traits: {Trait2 @ {#c3->#c2}};
	tag: ''MOP'';
	package: ''Traits-Tests'''
]

{ #category : 'tests - complex slots' }
TraitFluidClassDefinitionPrinterTest >> testDefinitionWithComplexSlot [
	"Fluid definition support complex slots."

	self assert: (self forClass: TMockWithComplexSlot) equals: 'Trait << #TMockWithComplexSlot
	slots: { #complexSlot => ObservableSlot };
	package: ''Traits-Tests'''
]

{ #category : 'tests - expanded' }
TraitFluidClassDefinitionPrinterTest >> testExpandedSubclassWithTraitOfClassWithTrait [

	self
		assert: (self expandedForClass: MockSubclassWithTrait)
		equals: 'MockClassWithTraitAndSlots << #MockSubclassWithTrait
	layout: FixedLayout;
	traits: {TMockTraitUser};
	slots: {};
	sharedVariables: {};
	sharedPools: {};
	tag: '''';
	package: ''Traits-Tests'''
]

{ #category : 'tests - expanded' }
TraitFluidClassDefinitionPrinterTest >> testExpandedTraitUserClassTrait [

	self
		assert: (self expandedForClass: TMockTraitUser classTrait)
		equals: 'Trait << TMockTraitUser classTrait
	traits: {TMockTrait classTrait};
	slots: {}'
]

{ #category : 'tests - expanded' }
TraitFluidClassDefinitionPrinterTest >> testExpandedTraitUser [

	self
		assert: (self expandedForClass: TMockTraitUser)
		equals: 'Trait << #TMockTraitUser
	traits: {TMockTrait};
	slots: {};
	tag: ''Mocks'';
	package: ''Traits-Tests'''
]

{ #category : 'tests - expanded' }
TraitFluidClassDefinitionPrinterTest >> testExpandedMetaclassWithTrait [

	self assert: (self expandedForClass: MOPTestClassD class) equals: 'Object class << MOPTestClassD class
	traits: {Trait2 classTrait};
	slots: {}'
]

{ #category : 'tests - expanded' }
TraitFluidClassDefinitionPrinterTest >> testExpandedTComparableClassTrait [

	self
		assert:  (self expandedForClass: TComparable classTrait)
		equals:  'Trait << TComparable classTrait
	traits: {};
	slots: {}'
]

{ #category : 'tests - expanded' }
TraitFluidClassDefinitionPrinterTest >> testExpandedTrait3ClassTrait [

	self
		assert: (self expandedForClass: Trait3 classTrait)
		equals:  'Trait << Trait3 classTrait
	traits: {Trait2 classTrait};
	slots: {}'
]

{ #category : 'tests - template' }
TraitFluidClassDefinitionPrinterTest >> testFullTraitTemplate [

	self assert: (FluidClassDefinitionPrinter new traitDefinitionTemplateInPackage: 'Traits' tag: nil named: #TMyTrait) equals: 'Trait << #TMyTrait
	traits: {};
	slots: {};
	tag: '''' ;
	package: ''Traits'''
]

{ #category : 'tests - metaclasses' }
TraitFluidClassDefinitionPrinterTest >> testMetaclassWithTrait [

	self assert: (self forClass: MOPTestClassD class) equals: 'Object class << MOPTestClassD class
	traits: {Trait2 classTrait}'
]

{ #category : 'tests - traits' }
TraitFluidClassDefinitionPrinterTest >> testMultiPools [

	self assert: (self forClass: MockClassWithPools) equals: 'Object << #MockClassWithPools
	sharedPools: { TraitMockPool . TraitMockPool2 };
	tag: ''Mocks'';
	package: ''Traits-Tests'''
]

{ #category : 'tests - traits' }
TraitFluidClassDefinitionPrinterTest >> testTComparableClassTrait [

	self assert: (self forClass: TComparable classTrait) equals: 'Trait << TComparable classTrait'
]

{ #category : 'tests - traits' }
TraitFluidClassDefinitionPrinterTest >> testTraitUserClassTrait [

	self
		assert: (self forClass: TMockTraitUser classTrait)
		equals: 'Trait << TMockTraitUser classTrait
	traits: {TMockTrait classTrait}'
]

{ #category : 'tests - traits' }
TraitFluidClassDefinitionPrinterTest >> testTIsEmpty [

	self
		assert: (self forClass: TIsEmpty)
		equals: 'Trait << #TIsEmpty
	tag: ''Base'';
	package: ''Kernel-Traits'''
]

{ #category : 'tests - traits' }
TraitFluidClassDefinitionPrinterTest >> testTSlot [

	self
		assert: (Trait << #TTUses slots: {  #x . #y }; package: 'Fake') build definitionString
		equals:
	'Trait << #TTUses
	slots: { #x . #y };
	package: ''_UnpackagedPackage'''
]

{ #category : 'tests - traits' }
TraitFluidClassDefinitionPrinterTest >> testTUses [

	self
		assert: ((Trait << #TTUses)
				 traits: TEmpty;
				 package: 'Fake') build definitionString
		equals: 'Trait << #TTUses
	traits: {TEmpty};
	package: ''_UnpackagedPackage'''
]

{ #category : 'tests - traits' }
TraitFluidClassDefinitionPrinterTest >> testTrait [

	self assert: (self forClass: MockClassWithTraitAndSlots) equals: 'Object << #MockClassWithTraitAndSlots
	traits: {TMockTrait};
	slots: { #first . #second . #third };
	tag: ''Mocks'';
	package: ''Traits-Tests'''
]

{ #category : 'tests - traits' }
TraitFluidClassDefinitionPrinterTest >> testTrait3 [

	self assert: (self forClass: Trait3 classTrait) equals: 'Trait << Trait3 classTrait
	traits: {Trait2 classTrait}'
]

{ #category : 'tests - traits' }
TraitFluidClassDefinitionPrinterTest >> testTrait3AndTag [

	self assert: (self forClass: Trait3) equals: 'Trait << #Trait3
	traits: {Trait2};
	tag: ''MOP'';
	package: ''Traits-Tests'''
]
