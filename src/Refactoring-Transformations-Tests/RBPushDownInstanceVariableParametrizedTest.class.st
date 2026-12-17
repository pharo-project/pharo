Class {
	#name : 'RBPushDownInstanceVariableParametrizedTest',
	#superclass : 'RBWithDifferentConstructorsParametrizedTest',
	#category : 'Refactoring-Transformations-Tests-Parametrized',
	#package : 'Refactoring-Transformations-Tests',
	#tag : 'Parametrized'
}

{ #category : 'building suites' }
RBPushDownInstanceVariableParametrizedTest class >> testParameters [
	^ ParametrizedTestMatrix new
		addCase: { #rbClass -> RBPushDownInstanceVariableRefactoring .
					  #constructor -> #variable:class: };
		addCase: { #rbClass -> RBPushDownVariableTransformation .
					  #constructor -> #instanceVariable:class: };
		yourself
]

{ #category : 'utilities' }
RBPushDownInstanceVariableParametrizedTest >> movedSlotLeafOfRootDefining: aSlot through: aSelector [
	"A subclass of a root class that defines aSlot, which the class builder gets through aSelector: #slots: for the instance side, #classSlots: for the class side"

	| root |
	root := self class classInstaller make: [ :aBuilder |
		        aBuilder
			        name: #RBMovedSlotRoot;
			        perform: aSelector with: { aSlot };
			        package: #RefactoringMovedSlotsForTest ].
	^ self class classInstaller make: [ :aBuilder |
		  aBuilder
			  superclass: root;
			  name: #RBMovedSlotLeaf;
			  package: #RefactoringMovedSlotsForTest ]
]

{ #category : 'running' }
RBPushDownInstanceVariableParametrizedTest >> setUp [

	super setUp.
	model := self modelOnClasses: { RBBasicLintRuleTestData . RBLintRuleTestData }
]

{ #category : 'running' }
RBPushDownInstanceVariableParametrizedTest >> tearDown [

	self packageOrganizer removePackage: #RefactoringMovedSlotsForTest.
	super tearDown
]

{ #category : 'tests - failures' }
RBPushDownInstanceVariableParametrizedTest >> testFailureNonExistantName [

	self shouldFail: (self createRefactoringWithModel: model andArguments:
			 { 'foo'. #RBBasicLintRuleTestData })
]

{ #category : 'tests' }
RBPushDownInstanceVariableParametrizedTest >> testModelPushDownKeepsTheKindOfTheSlot [
	"The classes exist only in the model, so the model alone knows the slot"

	| root leaf |
	model
		defineClass: [ :aBuilder |
			aBuilder
				superclass: Object;
				name: #RBModelSlotRoot;
				slots: { (ReChangeMockSlot named: #foo tag: 5) };
				package: #'Refactory-Test data' ];
		defineClass: [ :aBuilder |
			aBuilder
				superclassName: #RBModelSlotRoot;
				name: #RBModelSlotLeaf;
				package: #'Refactory-Test data' ].
	root := model classNamed: #RBModelSlotRoot.
	leaf := model classNamed: #RBModelSlotLeaf.

	self executeRefactoring: (self createRefactoringWithModel: model andArguments: { 'foo'. #RBModelSlotRoot }).

	self deny: (root directlyDefinesInstanceVariable: #foo).
	self assert: leaf localSlots first class equals: ReChangeMockSlot.
	self assert: leaf localSlots first tag equals: 5
]

{ #category : 'tests' }
RBPushDownInstanceVariableParametrizedTest >> testModelPushDownOnMetaclassSide [

	model defineClass: [ :aBuilder |
		aBuilder
			superclass: Object;
			name: #SomeClass;
			package: #'Refactory-Test data' ].
	(model metaclassNamed: #SomeClass) addInstanceVariable: 'foo'.
	model defineClass: [ :aBuilder |
		aBuilder
			superclassName: #SomeClass;
			name: #Subclass;
			package: #'Refactory-Test data' ].
	(model metaclassNamed: #Subclass) compile: 'foo ^foo' classified: #( #accessing ).
	self executeRefactoring: (self createRefactoringWithModel: model andArguments: { 'foo'. #'SomeClass class' }).
	self deny: ((model metaclassNamed: #SomeClass) directlyDefinesVariable: 'foo').
	self assert: ((model metaclassNamed: #Subclass) directlyDefinesVariable: 'foo')
]

{ #category : 'tests' }
RBPushDownInstanceVariableParametrizedTest >> testModelPushDownToMultipleSubclasses [

	model
		defineClass: [ :aBuilder |
			aBuilder
				superclass: Object;
				name: #SomeClass;
				slots: { #foo };
				package: #'Refactory-Test data' ];
		defineClass: [ :aBuilder |
			aBuilder
				superclassName: #SomeClass;
				name: #Subclass;
				package: #'Refactory-Test data' ].
	(model classNamed: #Subclass) compile: 'foo ^foo' classified: #( #accessing ).
	model defineClass: [ :aBuilder |
		aBuilder
			superclassName: #SomeClass;
			name: #AnotherSubclass;
			package: #'Refactory-Test data' ].
	(model classNamed: #AnotherSubclass) compile: 'bar ^foo' classified: #( #accessing ).
	self executeRefactoring: (self createRefactoringWithModel: model andArguments: { 'foo'. #SomeClass }).
	self deny: ((model classNamed: #SomeClass) directlyDefinesVariable: 'foo').
	self assert: ((model classNamed: #Subclass) directlyDefinesVariable: 'foo').
	self assert: ((model classNamed: #AnotherSubclass) directlyDefinesVariable: 'foo')
]

{ #category : 'tests' }
RBPushDownInstanceVariableParametrizedTest >> testModelRemoveUnusedVariable [

	model
		defineClass: [ :aBuilder |
			aBuilder
				superclass: Object;
				name: #SomeClass;
				slots: { #foo };
				package: #'Refactory-Test data' ];
		defineClass: [ :aBuilder |
			aBuilder
				superclassName: #SomeClass;
				name: #Subclass;
				package: #'Refactory-Test data' ].

	self executeRefactoring: (self createRefactoringWithModel: model andArguments: { 'foo'. #SomeClass }).
	self deny: ((model classNamed: #SomeClass) directlyDefinesVariable: 'foo').
	self assert: ((model classNamed: #Subclass) directlyDefinesVariable: 'foo')
]

{ #category : 'tests' }
RBPushDownInstanceVariableParametrizedTest >> testPushDownInstanceVariable [
	| refactoring |
	refactoring := self createRefactoringWithModel: model andArguments:
		{'foo1' . #RBLintRuleTestData}.
	self executeRefactoring: refactoring.
	(refactoring model classNamed: #RBLintRuleTestData) subclasses do:
		[ :each | self assert: (each directlyDefinesInstanceVariable: 'foo1') ]
]

{ #category : 'tests' }
RBPushDownInstanceVariableParametrizedTest >> testPushDownKeepsTheKindOfTheClassSideSlot [

	| leaf |
	leaf := self movedSlotLeafOfRootDefining: (ReChangeMockSlot named: #foo tag: 5) through: #classSlots:.

	(self createRefactoringWithArguments: { 'foo'. #'RBMovedSlotRoot class' }) execute.

	self deny: (leaf superclass class hasSlotNamed: #foo).
	self assert: (leaf class slotNamed: #foo) class equals: ReChangeMockSlot.
	self assert: (leaf class slotNamed: #foo) tag equals: 5
]

{ #category : 'tests' }
RBPushDownInstanceVariableParametrizedTest >> testPushDownKeepsTheKindOfTheSlot [

	| leaf |
	leaf := self movedSlotLeafOfRootDefining: (ReChangeMockSlot named: #foo tag: 5) through: #slots:.

	(self createRefactoringWithArguments: { 'foo'. #RBMovedSlotRoot }) execute.

	self deny: (leaf superclass hasSlotNamed: #foo).
	self assert: (leaf slotNamed: #foo) class equals: ReChangeMockSlot.
	self assert: (leaf slotNamed: #foo) tag equals: 5
]
