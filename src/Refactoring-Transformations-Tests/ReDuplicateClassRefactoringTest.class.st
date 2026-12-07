Class {
	#name : 'ReDuplicateClassRefactoringTest',
	#superclass : 'RBAbstractTransformationTest',
	#category : 'Refactoring-Transformations-Tests-Test',
	#package : 'Refactoring-Transformations-Tests',
	#tag : 'Test'
}

{ #category : 'tests' }
ReDuplicateClassRefactoringTest >> testDuplicateClassDefinedOnlyInModel [

	model defineClass: [ :builder |
		builder
			superclassName: #Object;
			name: #RBModelOnlyClass;
			package: #'Refactoring-Transformations-Tests' ].
	(ReDuplicateClassRefactoring
		model: model
		copyClass: #RBModelOnlyClass
		withName: #RBModelOnlyClassCopy
		in: #'Refactoring-Transformations-Tests') generateChanges.
	self assert: (model includesClassNamed: #RBModelOnlyClassCopy)
]

{ #category : 'tests' }
ReDuplicateClassRefactoringTest >> testDuplicateClassKeepsItsDefinition [

	| copy |
	model defineClass: [ :builder |
		builder
			superclassName: #Object;
			name: #RBModelOnlyClass;
			layout: VariableLayout;
			slots: { (ReChangeMockSlot named: #foo tag: 5) };
			classSlots: { (ReChangeMockSlot named: #bar tag: 6) };
			sharedVariables: { (ReChangeMockClassVariable named: #Shared tag: 7) };
			package: #'Refactoring-Transformations-Tests' ].
	(ReDuplicateClassRefactoring
		model: model
		copyClass: #RBModelOnlyClass
		withName: #RBModelOnlyClassCopy
		in: #'Refactoring-Transformations-Tests') generateChanges.

	copy := model classNamed: #RBModelOnlyClassCopy.
	self assert: copy layoutClass equals: VariableLayout.
	self assert: copy localSlots first class equals: ReChangeMockSlot.
	self assert: copy localSlots first tag equals: 5.
	self assert: copy classSide localSlots first class equals: ReChangeMockSlot.
	self assert: copy classSide localSlots first tag equals: 6.
	self assert: copy classVariables first class equals: ReChangeMockClassVariable.
	self assert: copy classVariables first tag equals: 7
]

{ #category : 'tests' }
ReDuplicateClassRefactoringTest >> testDuplicateClassLeavesTheVariablesOfItsTraitsToThem [
	"The copy uses the same traits, which give it their variables"

	| copy |
	(ReDuplicateClassRefactoring
		model: model
		copyClass: RBClassUsingSharedPoolForTestData
		withName: #RBClassUsingSharedPoolForTestDataCopy
		in: #'Refactoring-Transformations-Tests') generateChanges.

	copy := model classNamed: #RBClassUsingSharedPoolForTestDataCopy.
	self assert: copy traitComposition equals: RBClassUsingSharedPoolForTestData traitComposition.
	self assertEmpty: copy localSlots.
	self assert: (copy sharedPoolNames includes: #RBSharedPoolForTestData)
]

{ #category : 'tests' }
ReDuplicateClassRefactoringTest >> testDuplicateTrait [

	| refactoring duplicate addition |
	refactoring := ReDuplicateClassRefactoring
		model: model
		copyClass: TReTraitToBeUsedInDuplication
		withName: #TReDuplicatedTrait
		in: #'Refactoring-Transformations-Tests'.
	refactoring generateChanges.
	duplicate := model classNamed: #TReDuplicatedTrait.
	self assert: duplicate isTrait.
	self assert: (duplicate directlyDefinesMethod: #methodInTrait).
	addition := refactoring changes changes
		detect: [ :change | change isKindOf: ReAddClassChange ].
	self assert: addition builder isTrait
]

{ #category : 'tests' }
ReDuplicateClassRefactoringTest >> testDuplicateTraitKeepsItsSlots [

	| copy |
	model defineTrait: [ :builder |
		builder
			name: #TRBModelOnlyTrait;
			slots: { (ReChangeMockSlot named: #foo tag: 5) };
			classSlots: { (ReChangeMockSlot named: #bar tag: 6) };
			package: #'Refactoring-Transformations-Tests' ].
	(ReDuplicateClassRefactoring
		model: model
		copyClass: #TRBModelOnlyTrait
		withName: #TRBModelOnlyTraitCopy
		in: #'Refactoring-Transformations-Tests') generateChanges.
	copy := model classNamed: #TRBModelOnlyTraitCopy.
	self assert: copy localSlots first class equals: ReChangeMockSlot.
	self assert: copy localSlots first tag equals: 5.
	self assert: copy classSide localSlots first class equals: ReChangeMockSlot.
	self assert: copy classSide localSlots first tag equals: 6
]
