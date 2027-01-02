Class {
	#name : 'TraitOldPharoClassDefinitionPrinterTest',
	#superclass : 'TraitCommonClassDefinitionPrinterTest',
	#category : 'Traits-Tests',
	#package : 'Traits-Tests'
}

{ #category : 'helpers' }
TraitOldPharoClassDefinitionPrinterTest >> forClass: aClass [
	^ (OldPharoClassDefinitionPrinter oldPharo for: aClass) definitionString
]

{ #category : 'tests - traits' }
TraitOldPharoClassDefinitionPrinterTest >> testClassSideOfClassWithTrait [

	self
		assert: (self forClass: MockSubclassWithTrait class) equals: 'MockSubclassWithTrait class
	uses: TMockTraitUser classTrait
	instanceVariableNames: '''''
]

{ #category : 'tests - traits' }
TraitOldPharoClassDefinitionPrinterTest >> testComplexTrait [

	self assert: (self forClass: MOPTestClassD) equals: 'Object subclass: #MOPTestClassD
	uses: Trait2 @ {#c3->#c2}
	instanceVariableNames: ''''
	classVariableNames: ''''
	package: ' , self packageTagOfMOP
]

{ #category : 'tests - traits' }
TraitOldPharoClassDefinitionPrinterTest >> testMultiPools [

	self assert: (self forClass: MockClassWithPools) equals: 'Object subclass: #MockClassWithPools
	instanceVariableNames: ''''
	classVariableNames: ''''
	poolDictionaries: ''TraitMockPool TraitMockPool2''
	package: ''Traits-Tests-Mocks'''
]

{ #category : 'tests - traits' }
TraitOldPharoClassDefinitionPrinterTest >> testTComparableClassTrait [

	self assert: (self forClass: TComparable classTrait) equals: 'TComparable classTrait
	instanceVariableNames: '''''
]

{ #category : 'tests - traits' }
TraitOldPharoClassDefinitionPrinterTest >> testTEmpty [

	self assert: (self forClass: TEmpty classTrait) equals: 'TEmpty classTrait
	instanceVariableNames: '''''
]

{ #category : 'tests - traits' }
TraitOldPharoClassDefinitionPrinterTest >> testTraitUserClassTrait [

	self assert: (self forClass: TMockTraitUser classTrait) equals: 'TMockTraitUser classTrait
	uses: TMockTrait classTrait
	instanceVariableNames: '''''
]

{ #category : 'tests - traits' }
TraitOldPharoClassDefinitionPrinterTest >> testTIsEmpty [
	"to me this looks strange to have empty uses here when empty instancevariablenames are not displayed."

	self assert: (self forClass: TIsEmpty) equals: 'Trait named: #TIsEmpty
	instanceVariableNames: ''''
	package: ''Kernel-Traits-Base'''
]

{ #category : 'tests - traits' }
TraitOldPharoClassDefinitionPrinterTest >> testTrait [

	self assert: (self forClass: MockClassWithTraitAndSlots) equals: 'Object subclass: #MockClassWithTraitAndSlots
	uses: TMockTrait
	instanceVariableNames: ''first second third''
	classVariableNames: ''''
	package: ''Traits-Tests-Mocks'''
]

{ #category : 'tests - traits' }
TraitOldPharoClassDefinitionPrinterTest >> testTrait3 [

	self assert: (self forClass: Trait3 classTrait) equals: 'Trait3 classTrait
	uses: Trait2 classTrait
	instanceVariableNames: '''''
]

{ #category : 'tests - traits' }
TraitOldPharoClassDefinitionPrinterTest >> testTrait3AndTag [

	self assert: (self forClass: Trait3) equals: 'Trait named: #Trait3
	uses: Trait2
	instanceVariableNames: ''''
	package: ' , self packageTagOfMOP
]
