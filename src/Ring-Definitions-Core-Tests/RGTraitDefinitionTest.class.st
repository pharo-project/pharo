"
SUnit tests for trait definitions
"
Class {
	#name : 'RGTraitDefinitionTest',
	#superclass : 'TestCase',
	#category : 'Ring-Definitions-Core-Tests-Base',
	#package : 'Ring-Definitions-Core-Tests',
	#tag : 'Base'
}

{ #category : 'tests' }
RGTraitDefinitionTest >> testAddingMethods [
	| newMethod newClass |
	newClass := RGTraitDefinition named: #TIsEmpty.
	newMethod := (RGMethodDefinition named: #isNotEmpty)
		parent: newClass;
		protocol: 'testing';
		sourceCode:
			'isNotEmpty
	"Evaluate the given block with the receiver as argument, answering its value
	unless the receiver is empty, in which case answer the receiver."

	^ self isEmpty not'.

	self assert: newMethod isMeta not.
	self assert: newClass hasMethods not.

	newClass addMethod: newMethod.
	newClass
		addSelector: #size
		classified: 'accessing'
		sourced:
			'foo
							^lastIndex - firstIndex + 1'.

	self assert: newClass hasMethods.
	self assert: newClass selectors asSet equals: #(isNotEmpty size) asSet.
	self assert: (newClass includesSelector: #isNotEmpty).
	self assert: (newClass methodNamed: #isNotEmpty) equals: newMethod.
	self assert: newClass methods size equals: 2.
	self assert: newClass selectors size equals: 2.
	self assert: newClass allSelectors size equals: 2.	"no hierarchy"

	newMethod := newClass methodNamed: #size.
	self assert: newMethod parent equals: newClass.

	self assert: (newClass compiledMethodNamed: #isNotEmpty) isNotNil.
	self assert: (newClass compiledMethodNamed: #foo) isNil
]

{ #category : 'tests' }
RGTraitDefinitionTest >> testAsFullTraitDefinition [

	| rgClass |
	rgClass := TIsEmpty asRingDefinition.
	self assertEmpty: rgClass methods.
	self assert: rgClass superclass isNil.
	self assertEmpty: rgClass subclasses.
	self assert: rgClass package name equals: #'Kernel-Traits'.

	rgClass := TIsEmpty asFullRingDefinition.
	self denyEmpty: rgClass methods.
	self assert: (rgClass methodNamed: #isNotEmpty) package isNotNil.
	self assert: rgClass superclass isNotNil.
	self assert: rgClass superclass name equals: #Trait.
	self assertEmpty: rgClass subclasses.
	self assert: rgClass package isNotNil.
	self assert: rgClass package equals: rgClass instanceSide package.
	self assert: rgClass package name equals: #'Kernel-Traits'.
	self assert: rgClass packageTag equals: #Base.

	self assert: rgClass superclass superclass isNil.
	self assert: rgClass superclass package name equals: #Traits.

	rgClass := TEmpty classSide asFullRingDefinition.
	self assert: rgClass package equals: rgClass classSide package
]

{ #category : 'tests' }
RGTraitDefinitionTest >> testAsTraitDefinition [

	| newTrait |
	newTrait := TEmpty asRingDefinition.
	self assert: newTrait isRingObject.
	self assert: newTrait isTrait.
	self assert: newTrait name identicalTo: #TEmpty.
	self assert: newTrait package isNotNil.
	self assert: newTrait packageTag isNotNil.
	self assert: newTrait superclassName isNotNil.


	self assert: newTrait classSide isRingObject.
	self assert: newTrait classSide isTrait.
	self assert: newTrait classSide traitCompositionSource equals: '{}'
]

{ #category : 'tests' }
RGTraitDefinitionTest >> testExistingTrait [
	| newClass metaClass |
	newClass := RGTraitDefinition named: #TEmpty.
	self assert: newClass isTrait.
	self assert: newClass isDefined.
	self assert: newClass realClass equals: TEmpty.
	self assert: newClass isMeta not.

	newClass withMetaclass.
	self assert: newClass hasMetaclass.
	metaClass := newClass classSide.
	self assert: metaClass isMeta.
	self assert: metaClass name equals: #'TEmpty classTrait'.
	self assert: metaClass instanceSide equals: newClass.
	self assert: metaClass realClass equals: TEmpty classSide
]

{ #category : 'tests' }
RGTraitDefinitionTest >> testNonExistingClass [

	| newClass |
	newClass := RGTraitDefinition named: #TConnection.
	self assert: newClass isTrait.
	self assert: newClass hasMetaclass not.
	self assert: newClass hasComment not.
	self assert: newClass hasStamp not.
	self assert: newClass parent equals: Smalltalk globals.
	self assert: newClass package isNil.
	self assert: newClass packageTag isNil.
	self assert: newClass hasMethods not.
	self assert: newClass hasSuperclass not.
	self assert: newClass hasTraitComposition not.
	self assert: newClass isDefined not.
	self assert: newClass hasProtocols not
]

{ #category : 'tests' }
RGTraitDefinitionTest >> testTraitEquality [

	| newClass |
	self assert: TEmpty asRingDefinition equals: TEmpty asRingDefinition.

	newClass := TEmpty asRingDefinition package: (RGPackageDefinition named: #Kernel).
	self assert: TEmpty asRingDefinition equals: newClass
]
