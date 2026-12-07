Class {
	#name : 'RBPushDownInstanceVariableParametrizedTest',
	#superclass : 'RBWithDifferentConstructorsParametrizedTest',
	#category : 'Refactoring-Transformations-Tests-Parametrized',
	#package : 'Refactoring-Transformations-Tests',
	#tag : 'Parametrized'
}

{ #category : 'tests' }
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
	"A subclass of a root class that defines aSlot, which the class builder gets through aSelector: #slots: for the instance side, #classSlots: for the class side. The classes exist only in the model"

	model
		defineClass: [ :aBuilder |
			aBuilder
				superclass: Object;
				name: #RBMovedSlotRoot;
				perform: aSelector with: { aSlot };
				package: #'Refactory-Test data' ];
		defineClass: [ :aBuilder |
			aBuilder
				superclassName: #RBMovedSlotRoot;
				name: #RBMovedSlotLeaf;
				package: #'Refactory-Test data' ].
	^ model classNamed: #RBMovedSlotLeaf
]

{ #category : 'running' }
RBPushDownInstanceVariableParametrizedTest >> setUp [

	super setUp.
	model := self modelOnClasses: { RBBasicLintRuleTestData . RBLintRuleTestData }
]

{ #category : 'failure tests' }
RBPushDownInstanceVariableParametrizedTest >> testFailureNonExistantName [

	self shouldFail: (self createRefactoringWithModel: model andArguments:
			 { 'foo'. #RBBasicLintRuleTestData })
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

	self executeRefactoring: (self createRefactoringWithModel: model andArguments: { 'foo'. #'RBMovedSlotRoot class' }).

	self deny: (leaf superclass classSide directlyDefinesInstanceVariable: #foo).
	self assert: leaf classSide localSlots first class equals: ReChangeMockSlot.
	self assert: leaf classSide localSlots first tag equals: 5
]

{ #category : 'tests' }
RBPushDownInstanceVariableParametrizedTest >> testPushDownKeepsTheKindOfTheSlot [

	| leaf |
	leaf := self movedSlotLeafOfRootDefining: (ReChangeMockSlot named: #foo tag: 5) through: #slots:.

	self executeRefactoring: (self createRefactoringWithModel: model andArguments: { 'foo'. #RBMovedSlotRoot }).

	self deny: (leaf superclass directlyDefinesInstanceVariable: #foo).
	self assert: leaf localSlots first class equals: ReChangeMockSlot.
	self assert: leaf localSlots first tag equals: 5
]
