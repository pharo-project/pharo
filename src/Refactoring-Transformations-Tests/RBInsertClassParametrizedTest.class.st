Class {
	#name : 'RBInsertClassParametrizedTest',
	#superclass : 'RBAbstractRefactoringTest',
	#category : 'Refactoring-Transformations-Tests-Parametrized',
	#package : 'Refactoring-Transformations-Tests',
	#tag : 'Parametrized'
}

{ #category : 'building suites' }
RBInsertClassParametrizedTest class >> testParameters [
	^ ParametrizedTestMatrix new
		addCase: { #rbClass -> RBInsertNewClassRefactoring };
		addCase: { #rbClass -> RBInsertNewClassTransformation };
		yourself
]

{ #category : 'accessing' }
RBInsertClassParametrizedTest >> constructor [
	"There is not one specific constructor."

	^ self shouldNotImplement
]

{ #category : 'running' }
RBInsertClassParametrizedTest >> setUp [

	super setUp.
	model := self rbModelForVariableTest
]

{ #category : 'tests - failures' }
RBInsertClassParametrizedTest >> testFailureEmptyPackage [

	self shouldFail: ((rbClass className: #FooTest)
			 superclass: #RBAbstractRefactoringTest;
			 subclasses: { self class };
			 packageName: #'')
]

{ #category : 'tests - failures' }
RBInsertClassParametrizedTest >> testFailureExistingClassName [

	self shouldFail: ((rbClass className: #Object)
			 superclass: self class name;
			 packageName: #'Refactoring-Testing')
]

{ #category : 'tests - failures' }
RBInsertClassParametrizedTest >> testFailureModelExistingClassName [

	self shouldFail: ((rbClass model: model className: #Foo)
			 superclass: #Object;
			 packageName: #'Refactoring-Testing')
]

{ #category : 'tests - failures' }
RBInsertClassParametrizedTest >> testFailureModelInvalidSubclass [

	self shouldFail: ((rbClass model: model className: #Foo2)
			 superclass: #Object;
			 subclasses: { (model classNamed: #Bar) };
			 packageName: #'Refactoring-Testing')
]

{ #category : 'tests - failures' }
RBInsertClassParametrizedTest >> testFailureModelIsEmtpy [
	| environment |
	environment := RBClassEnvironment onEnvironment: RBBrowserEnvironment new
							classes: #( ).
	model := self defaultNamespaceClass onEnvironment: environment.
	
	self shouldFail: ((rbClass model: model className: #Foo2)
			 superclass: #Object;
			 subclasses: { (model classNamed: #Bar) };
			 packageName: #'Refactoring-Testing')
]

{ #category : 'tests - failures' }
RBInsertClassParametrizedTest >> testFailureModelMissingSuperclass [

	model := self modelWithoutRealClasses: #( Object ).

	self shouldFail: ((rbClass model: model className: #Foo2)
			 superclass: #Object;
			 subclasses: { (model classNamed: #Bar) };
			 packageName: #'Refactoring-Testing')
]

{ #category : 'tests - failures' }
RBInsertClassParametrizedTest >> testFailureNonImmediateSubclassOfSuperclass [

	self shouldFail: ((rbClass className: #Foo)
			 superclass: #RBCompositeLintRuleTestData;
			 subclasses: { RBBasicLintRuleTestData };
			 packageName: #'Refactoring-Testing')
]

{ #category : 'tests - failures' }
RBInsertClassParametrizedTest >> testFailureSubclassIsMetaslass [

	self shouldFail: ((rbClass className: #Foo)
			 superclass: #RBLintRuleTestData;
			 subclasses: { RBCompositeLintRuleTestData class };
			 packageName: #'Refactoring-Testing')
]

{ #category : 'tests - failures' }
RBInsertClassParametrizedTest >> testFailureSuperclassIsMetaclass [

	self shouldFail: ((rbClass className: #Foo)
			 superclass: self class class name;
			 packageName: #'Refactoring-Testing')
]

{ #category : 'tests' }
RBInsertClassParametrizedTest >> testInsertClassKeepsTheLayoutOfTheSubclass [

	| refactoring arrayDefinition |
	refactoring := (rbClass className: #InsertedClass)
		               superclass: #ArrayedCollection;
		               subclasses: { Array };
		               packageName: #'Refactoring-Testing'.
	self executeRefactoring: refactoring.

	arrayDefinition := refactoring changes changes detect: [ :each | each changeClassName = #Array ].
	self assert: arrayDefinition builder layoutClass equals: VariableLayout
]

{ #category : 'tests' }
RBInsertClassParametrizedTest >> testInsertClassKeepsTheVariablesOfTheSubclassTraits [
	"A class definition lists only the class's own slots: the model keeps those its traits give it"

	| refactoring subclass |
	refactoring := (rbClass className: #InsertedClass)
		               superclass: #Object;
		               subclasses: { RBClassUsingSharedPoolForTestData };
		               packageName: #'Refactoring-Testing'.
	self executeRefactoring: refactoring.

	subclass := refactoring model classNamed: #RBClassUsingSharedPoolForTestData.
	self assert: subclass superclass name equals: #InsertedClass.
	self assert: (subclass directlyDefinesInstanceVariable: #var1).
	self assertEmpty: subclass localSlots
]

{ #category : 'tests' }
RBInsertClassParametrizedTest >> testInsertClassWithinExistingHiearchy [

	| refactoring insertedClass parentOfInsertedClass childOfInsertedClass |
	refactoring := (rbClass className: #InsertedClass)
		               superclass: #RBAbstractRefactoringTest;
		               subclasses: { self class };
		               packageName: #'Refactoring-Testing'.
	self executeRefactoring: refactoring.

	insertedClass := refactoring model classNamed: #InsertedClass.
	parentOfInsertedClass := refactoring model classNamed: #RBAbstractRefactoringTest.
	childOfInsertedClass := refactoring model classNamed: self class name.

	"The inserted class is correctly inserted between the currrent class and its superclass.
	The checks only check the inserted-superclass link."
	self assert: insertedClass superclass equals: parentOfInsertedClass.
	self assert: (parentOfInsertedClass subclasses includes: insertedClass).

	"Metaclasses are correctly linked"
	self assert: insertedClass classSide superclass equals: parentOfInsertedClass classSide.
	self assert: (parentOfInsertedClass classSide subclasses includes: insertedClass classSide).

	"The inserted class is correctly inserted between the currrent class and its superclass.
	The checks only check the insertedclass and its subclasses."
	self assert: childOfInsertedClass superclass equals: insertedClass.
	self assert: (insertedClass subclasses includes: childOfInsertedClass).
	self assert: childOfInsertedClass classSide superclass equals: insertedClass classSide.
	self assert: (insertedClass classSide subclasses includes: childOfInsertedClass classSide)
]

{ #category : 'tests' }
RBInsertClassParametrizedTest >> testModelInsertClass [

	| refactoring insertedClass superClass subclass |
	superClass := model classNamed: #Foo.
	subclass := model classNamed: #Bar.

	refactoring := (rbClass model: model className: #InsertedClass)
		               superclass: superClass name;
		               subclasses: { subclass };
		               packageName: #'Refactoring-Testing'.

	self executeRefactoring: refactoring.

	insertedClass := model classNamed: #InsertedClass.
	self assert: insertedClass superclass equals: superClass.
	self assert: (superClass subclasses includes: insertedClass).

	self assert: insertedClass classSide superclass equals: superClass classSide.
	self assert: (superClass classSide subclasses includes: insertedClass classSide).

	self assert: subclass superclass equals: insertedClass.
	self assert: (insertedClass subclasses includes: subclass).
	self assert: subclass classSide superclass equals: insertedClass classSide.
	self assert: (insertedClass classSide subclasses includes: subclass classSide)
]

{ #category : 'tests' }
RBInsertClassParametrizedTest >> testModelInsertClassFromBehaviorSuperclass [

	| refactoring insertedClass superClass subclass |
	superClass := model classNamed: #Foo.
	subclass := model classNamed: #Bar.

	refactoring := (rbClass model: model className: #InsertedClass)
		               superclass: superClass;
		               subclasses: { subclass };
		               packageName: #'Refactoring-Testing'.

	self executeRefactoring: refactoring.

	insertedClass := model classNamed: #InsertedClass.
	self assert: insertedClass superclass equals: superClass.
	self assert: insertedClass classSide superclass equals: superClass classSide.

	self assert: subclass superclass equals: insertedClass.
	self assert: subclass classSide superclass equals: insertedClass classSide.

]

{ #category : 'tests' }
RBInsertClassParametrizedTest >> testModelInsertClassKeepsTheKindsOfTheSubclassClassVariables [

	| subclass variable |
	model defineClass: [ :aBuilder |
		aBuilder
			superclassName: #Foo;
			name: #RBReparentedClass;
			sharedVariables: { (ReChangeMockClassVariable named: #Shared tag: 5) };
			package: #'Refactory-Test data' ].
	subclass := model classNamed: #RBReparentedClass.

	self executeRefactoring: ((rbClass model: model className: #InsertedClass)
			 superclass: #Foo;
			 subclasses: { subclass };
			 packageName: #'Refactoring-Testing').

	variable := subclass classVariables first.
	self assert: variable class equals: ReChangeMockClassVariable.
	self assert: variable tag equals: 5
]

{ #category : 'tests' }
RBInsertClassParametrizedTest >> testModelInsertClassKeepsTheKindsOfTheSubclassSlots [
	"Inserting a class redefines each subclass, with the slots of both its sides"

	| subclass |
	model defineClass: [ :aBuilder |
		aBuilder
			superclassName: #Foo;
			name: #RBReparentedClass;
			slots: { (ReChangeMockSlot named: #foo tag: 5) };
			classSlots: { (ReChangeMockSlot named: #bar tag: 6) };
			package: #'Refactory-Test data' ].
	subclass := model classNamed: #RBReparentedClass.

	self executeRefactoring: ((rbClass model: model className: #InsertedClass)
			 superclass: #Foo;
			 subclasses: { subclass };
			 packageName: #'Refactoring-Testing').

	self assert: subclass superclass equals: (model classNamed: #InsertedClass).
	self assert: subclass localSlots first class equals: ReChangeMockSlot.
	self assert: subclass localSlots first tag equals: 5.
	self assert: subclass classSide localSlots first class equals: ReChangeMockSlot.
	self assert: subclass classSide localSlots first tag equals: 6
]
