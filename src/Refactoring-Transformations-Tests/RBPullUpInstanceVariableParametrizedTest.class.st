Class {
	#name : 'RBPullUpInstanceVariableParametrizedTest',
	#superclass : 'RBWithDifferentConstructorsParametrizedTest',
	#category : 'Refactoring-Transformations-Tests-SingleParametrized',
	#package : 'Refactoring-Transformations-Tests',
	#tag : 'SingleParametrized'
}

{ #category : 'building suites' }
RBPullUpInstanceVariableParametrizedTest class >> testParameters [
	^ ParametrizedTestMatrix new
		addCase: { #rbClass -> RePullUpInstanceVariableRefactoring .
					  #constructor -> #variable:class: };
		addCase: { #rbClass -> RBPullUpVariableTransformation .
					  #constructor -> #instanceVariable:class: };
		yourself
]

{ #category : 'utilities' }
RBPullUpInstanceVariableParametrizedTest >> movedSlotRootWithLeavesDefining: aCollectionOfSlotArrays through: aSelector [
	"A root class with no slot, and a subclass for each array of aCollectionOfSlotArrays, which the class builder gets through aSelector: #slots: for the instance side, #classSlots: for the class side"

	| root |
	root := self class classInstaller make: [ :aBuilder |
		        aBuilder
			        name: #RBMovedSlotRoot;
			        package: #RefactoringMovedSlotsForTest ].
	aCollectionOfSlotArrays doWithIndex: [ :slots :index |
		self class classInstaller make: [ :aBuilder |
			aBuilder
				superclass: root;
				name: ('RBMovedSlotLeaf' , index printString) asSymbol;
				perform: aSelector with: slots;
				package: #RefactoringMovedSlotsForTest ] ].
	^ root
]

{ #category : 'running' }
RBPullUpInstanceVariableParametrizedTest >> setUp [

	super setUp.
	model := self modelOnClasses: { RBLintRuleTestData . RBBasicLintRuleTestData . RBFooLintRuleTestData }
]

{ #category : 'running' }
RBPullUpInstanceVariableParametrizedTest >> tearDown [

	self packageOrganizer removePackage: #RefactoringMovedSlotsForTest.
	super tearDown
]

{ #category : 'tests - failures' }
RBPullUpInstanceVariableParametrizedTest >> testFailurePullUpVariableNotDefined [

	self shouldFail: (self createRefactoringWithModel: model andArguments:
			 { 'notDefinedVariable'. #RBLintRuleTestData })
]

{ #category : 'tests' }
RBPullUpInstanceVariableParametrizedTest >> testModelPullUpKeepsTheKindOfTheClassSideSlot [
	"The classes exist only in the model, so the model alone knows the slots"

	| root |
	model defineClass: [ :aBuilder |
		aBuilder
			superclass: Object;
			name: #RBModelSlotRoot;
			package: #'Refactory-Test data' ].
	#( #RBModelSlotLeaf1 #RBModelSlotLeaf2 ) do: [ :leafName |
		model defineClass: [ :aBuilder |
			aBuilder
				superclassName: #RBModelSlotRoot;
				name: leafName;
				classSlots: { (ReChangeMockSlot named: #foo tag: 5) };
				package: #'Refactory-Test data' ] ].
	root := model classNamed: #RBModelSlotRoot.

	self executeRefactoring: (self createRefactoringWithModel: model andArguments: { 'foo'. #'RBModelSlotRoot class' }).

	self assert: root classSide localSlots first class equals: ReChangeMockSlot.
	self assert: root classSide localSlots first tag equals: 5.
	self deny: ((model classNamed: #RBModelSlotLeaf1) classSide directlyDefinesInstanceVariable: #foo)
]

{ #category : 'tests' }
RBPullUpInstanceVariableParametrizedTest >> testPullUpInstVar [
	| refactoring root firstChild secondChild |
	model
		defineClass: [ :aBuilder |
			aBuilder
				superclass: Object;
				name: #PullUpInstanceVariableRoot;
				package: #'Refactory-Test data' ];
		defineClass: [ :aBuilder |
			aBuilder
				superclassName: #PullUpInstanceVariableRoot;
				name: #PullUpInstanceVariableFirstChild;
				slots: { #result };
				package: #'Refactory-Test data' ];
		defineClass: [ :aBuilder |
			aBuilder
				superclassName: #PullUpInstanceVariableRoot;
				name: #PullUpInstanceVariableSecondChild;
				slots: { #result };
				package: #'Refactory-Test data' ].
	refactoring := self createRefactoringWithModel: model andArguments:
			{ 'result'. #PullUpInstanceVariableRoot }.
	self executeRefactoring: refactoring.
	root := refactoring model classNamed: #PullUpInstanceVariableRoot.
	firstChild := refactoring model classNamed: #PullUpInstanceVariableFirstChild.
	secondChild := refactoring model classNamed: #PullUpInstanceVariableSecondChild.
	self assert: (root
		directlyDefinesInstanceVariable: 'result').
	self deny: (firstChild
		directlyDefinesInstanceVariable: 'result').
	self deny: (secondChild
		directlyDefinesInstanceVariable: 'result')
]

{ #category : 'tests' }
RBPullUpInstanceVariableParametrizedTest >> testPullUpInstVarOnMetaclass [
	| refactoring root firstChild secondChild |
	model
		defineClass: [ :aBuilder |
			aBuilder
				superclass: Object;
				name: #PullUpClassSideInstanceVariableRoot;
				package: #'Refactory-Test data' ];
		defineClass: [ :aBuilder |
			aBuilder
				superclassName: #PullUpClassSideInstanceVariableRoot;
				name: #PullUpClassSideInstanceVariableFirstChild;
				package: #'Refactory-Test data' ];
		defineClass: [ :aBuilder |
			aBuilder
				superclassName: #PullUpClassSideInstanceVariableRoot;
				name: #PullUpClassSideInstanceVariableSecondChild;
				package: #'Refactory-Test data' ].
	root := model classNamed: #PullUpClassSideInstanceVariableRoot.
	firstChild := model classNamed: #PullUpClassSideInstanceVariableFirstChild.
	secondChild := model classNamed: #PullUpClassSideInstanceVariableSecondChild.
	firstChild classSide addInstanceVariable: #result.
	secondChild classSide addInstanceVariable: #result.

	refactoring := self createRefactoringWithModel: model andArguments:
			{ #result. root classSide }.
	self executeRefactoring: refactoring.

	self assert: (root classSide directlyDefinesInstanceVariable: #result).
	self deny: (firstChild classSide directlyDefinesInstanceVariable: #result).
	self deny: (secondChild classSide directlyDefinesInstanceVariable: #result)
]

{ #category : 'tests' }
RBPullUpInstanceVariableParametrizedTest >> testPullUpKeepsTheKindOfTheClassSideSlot [

	| root |
	root := self
		        movedSlotRootWithLeavesDefining: {
			        { (ReChangeMockSlot named: #foo tag: 5) }.
			        { (ReChangeMockSlot named: #foo tag: 5) } }
		        through: #classSlots:.

	(self createRefactoringWithArguments: { 'foo'. #'RBMovedSlotRoot class' }) execute.

	self assert: (root class slotNamed: #foo) class equals: ReChangeMockSlot.
	self assert: (root class slotNamed: #foo) tag equals: 5.
	self deny: (root subclasses anySatisfy: [ :each | each class definesSlotNamed: #foo ])
]

{ #category : 'tests' }
RBPullUpInstanceVariableParametrizedTest >> testPullUpKeepsTheKindOfTheSlot [
	"The subclasses agree on the slot's definition, wherever each places it among its slots"

	| root |
	root := self
		        movedSlotRootWithLeavesDefining: {
			        {
				        #bar.
				        (ReChangeMockSlot named: #foo tag: 5) }.
			        { (ReChangeMockSlot named: #foo tag: 5) } }
		        through: #slots:.

	(self createRefactoringWithArguments: { 'foo'. #RBMovedSlotRoot }) execute.

	self assert: (root slotNamed: #foo) class equals: ReChangeMockSlot.
	self assert: (root slotNamed: #foo) tag equals: 5.
	self deny: (root subclasses anySatisfy: [ :each | each definesSlotNamed: #foo ])
]

{ #category : 'tests' }
RBPullUpInstanceVariableParametrizedTest >> testPullUpOfDifferentSlotsAddsAnInstanceVariable [
	"The subclasses disagree on the slot: none of them wins"

	| root |
	root := self
		        movedSlotRootWithLeavesDefining: {
			        { (ReChangeMockSlot named: #foo tag: 5) }.
			        { (ReChangeMockSlot named: #foo tag: 6) } }
		        through: #slots:.

	(self createRefactoringWithArguments: { 'foo'. #RBMovedSlotRoot }) execute.

	self assert: (root slotNamed: #foo) class equals: InstanceVariableSlot
]
