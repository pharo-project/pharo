Class {
	#name : 'TraitLegacyPharoClassDefinitionPrinterTest',
	#superclass : 'TraitCommonClassDefinitionPrinterTest',
	#category : 'Traits-Tests',
	#package : 'Traits-Tests'
}

{ #category : 'helpers' }
TraitLegacyPharoClassDefinitionPrinterTest >> forClass: aClass [
	^ (ClassDefinitionPrinter legacy for: aClass) definitionString
]

{ #category : 'tests - traits' }
TraitLegacyPharoClassDefinitionPrinterTest >> testClassSideOfClassWithTrait [

	self
		assert: (self forClass: MockSubclassWithTrait class) equals: 'MockSubclassWithTrait class
	instanceVariableNames: '''''
]

{ #category : 'tests - traits' }
TraitLegacyPharoClassDefinitionPrinterTest >> testClassUsingComplexTrait [

	self assert: (self forClass: MOPTestClassD) equals: 'Object subclass: #MOPTestClassD
	uses: Trait2 @ {#c3->#c2}
	instanceVariableNames: ''''
	classVariableNames: ''''
	poolDictionaries: ''''
	category: ' , self packageTagOfMOP
]

{ #category : 'tests - traits' }
TraitLegacyPharoClassDefinitionPrinterTest >> testComplexTrait [

	self assert: (self forClass: Trait4) equals: 'Trait named: #Trait4
	 uses: Trait1 + (Trait2 - {#c})
	 package: ' , self packageTagOfMOP
]

{ #category : 'tests - traits' }
TraitLegacyPharoClassDefinitionPrinterTest >> testMultiPools [

	self
		assert: (self forClass: MockClassWithPools)
		equals: 'Object subclass: #MockClassWithPools
	instanceVariableNames: ''''
	classVariableNames: ''''
	poolDictionaries: ''TraitMockPool TraitMockPool2''
	category: ''Traits-Tests-Mocks'''
]

{ #category : 'tests - traits' }
TraitLegacyPharoClassDefinitionPrinterTest >> testTComparableClassTrait [

	self assert: (self forClass: TComparable classTrait) equals: 'TComparable classTrait
	instanceVariableNames: '''''
]

{ #category : 'tests - traits' }
TraitLegacyPharoClassDefinitionPrinterTest >> testTEmpty [

	self assert: (self forClass: TEmpty classTrait) equals: 'TEmpty classTrait
	instanceVariableNames: '''''
]

{ #category : 'tests - traits' }
TraitLegacyPharoClassDefinitionPrinterTest >> testTraitUserClassTrait [

	self assert: (self forClass: TMockTraitUser classTrait) equals: 'TMockTraitUser classTrait
	instanceVariableNames: '''''
]

{ #category : 'tests - traits' }
TraitLegacyPharoClassDefinitionPrinterTest >> testTIsEmpty [
	"to me this looks strange to have empty uses here when empty instancevariablenames are not displayed."

	self assert: (self forClass: TIsEmpty) equals: 'Trait named: #TIsEmpty
	 uses: {}
	 package: ''Kernel-Traits-Base'''
]

{ #category : 'tests - traits' }
TraitLegacyPharoClassDefinitionPrinterTest >> testTrait [

	self assert: (self forClass: MockClassWithTraitAndSlots) equals: 'Object subclass: #MockClassWithTraitAndSlots
	uses: TMockTrait
	instanceVariableNames: ''first second third''
	classVariableNames: ''''
	poolDictionaries: ''''
	category: ''Traits-Tests-Mocks'''
]

{ #category : 'tests - traits' }
TraitLegacyPharoClassDefinitionPrinterTest >> testTrait3 [

	self assert: (self forClass: Trait3 classTrait) equals: 'Trait3 classTrait
	instanceVariableNames: '''''
]

{ #category : 'tests - traits' }
TraitLegacyPharoClassDefinitionPrinterTest >> testTrait3AndTag [

	self assert: (self forClass: Trait3) equals: 'Trait named: #Trait3
	 uses: Trait2
	 package: ' , self packageTagOfMOP
]
