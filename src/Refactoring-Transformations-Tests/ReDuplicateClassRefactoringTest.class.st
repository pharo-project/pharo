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
ReDuplicateClassRefactoringTest >> testDuplicateClassLeavesTheSlotsOfTheSuperclassToIt [
	"Asking whether the copy fits under an installed superclass changes nothing in that class"

	(ReDuplicateClassRefactoring
		 model: model
		 copyClass: MyClassB
		 withName: #RBModelOnlyClassCopy
		 in: #'Refactoring-Transformations-Tests')
		superclassName: #MyClassA;
		generateChanges.

	self deny: MyClassA slots isEmpty.
	MyClassA slots do: [ :slot | self assert: slot owningClass identicalTo: MyClassA ]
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
ReDuplicateClassRefactoringTest >> testDuplicateClassUnderTheChosenSuperclass [

	model defineClass: [ :builder |
		builder
			superclassName: #Object;
			name: #RBModelOnlySuperclass;
			package: #'Refactoring-Transformations-Tests' ].
	model defineClass: [ :builder |
		builder
			superclassName: #Object;
			name: #RBModelOnlyClass;
			slots: { #foo };
			package: #'Refactoring-Transformations-Tests' ].
	(model classNamed: #RBModelOnlyClass) compile: 'foo ^ foo' classified: #( #accessing ).
	(ReDuplicateClassRefactoring
		model: model
		copyClass: #RBModelOnlyClass
		withName: #RBModelOnlyClassCopy
		in: #'Refactoring-Transformations-Tests')
		superclassName: #RBModelOnlySuperclass;
		generateChanges.

	self assert: (model classNamed: #RBModelOnlyClassCopy) superclass equals: (model classNamed: #RBModelOnlySuperclass).
	self assert: ((model classNamed: #RBModelOnlyClassCopy) directlyDefinesMethod: #foo)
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

{ #category : 'tests' }
ReDuplicateClassRefactoringTest >> testFailureDuplicateClassUnderASuperclassDefiningItsVariables [
	"The chosen superclass already defines a variable of the class: the copy could not define it again"

	model defineClass: [ :builder |
		builder
			superclassName: #Object;
			name: #RBModelOnlySuperclass;
			slots: { #foo };
			classSlots: { #bar };
			sharedVariables: { #Shared };
			package: #'Refactoring-Transformations-Tests' ].
	{
		[ :builder | builder slots: { #foo } ].
		[ :builder | builder classSlots: { #bar } ].
		[ :builder | builder sharedVariables: { #Shared } ] } do: [ :variables |
		model defineClass: [ :builder |
			builder
				superclassName: #Object;
				name: #RBModelOnlyClass;
				package: #'Refactoring-Transformations-Tests'.
			variables value: builder ].
		self shouldFail: ((ReDuplicateClassRefactoring
				  model: model
				  copyClass: #RBModelOnlyClass
				  withName: #RBModelOnlyClassCopy
				  in: #'Refactoring-Transformations-Tests')
				 superclassName: #RBModelOnlySuperclass;
				 yourself) ]
]

{ #category : 'tests' }
ReDuplicateClassRefactoringTest >> testFailureDuplicateClassUnderASuperclassLackingTheVariablesItsMethodsUse [
	"A copied method would not compile without a variable the class gets from its superclass"

	model defineClass: [ :builder |
		builder
			superclassName: #Object;
			name: #RBModelOnlySuperclass;
			package: #'Refactoring-Transformations-Tests' ].
	model defineClass: [ :builder |
		builder
			superclassName: #Object;
			name: #RBModelOnlyBase;
			slots: { #inherited };
			sharedVariables: { #Inherited };
			package: #'Refactoring-Transformations-Tests' ].
	#( 'useInherited ^ inherited' 'useInherited ^ Inherited' ) do: [ :source |
		model defineClass: [ :builder |
			builder
				superclassName: #RBModelOnlyBase;
				name: #RBModelOnlyClass;
				package: #'Refactoring-Transformations-Tests' ].
		(model classNamed: #RBModelOnlyClass) compile: source classified: #( #accessing ).
		self shouldFail: ((ReDuplicateClassRefactoring
				  model: model
				  copyClass: #RBModelOnlyClass
				  withName: #RBModelOnlyClassCopy
				  in: #'Refactoring-Transformations-Tests')
				 superclassName: #RBModelOnlySuperclass;
				 yourself) ]
]

{ #category : 'tests' }
ReDuplicateClassRefactoringTest >> testFailureDuplicateClassUnderASuperclassThatCannotTakeIt [
	"A byte class cannot have a subclass with slots, and a metaclass or a trait cannot be the superclass of a class"

	model defineClass: [ :builder |
		builder
			superclassName: #Object;
			name: #RBModelOnlyClass;
			slots: { #foo };
			package: #'Refactoring-Transformations-Tests' ].
	#( #ByteArray #'Object class' #TComparable ) do: [ :superclassName |
		self shouldFail: ((ReDuplicateClassRefactoring
				  model: model
				  copyClass: #RBModelOnlyClass
				  withName: #RBModelOnlyClassCopy
				  in: #'Refactoring-Transformations-Tests')
				 superclassName: superclassName;
				 yourself) ]
]
