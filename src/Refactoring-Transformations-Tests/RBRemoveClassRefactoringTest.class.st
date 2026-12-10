Class {
	#name : 'RBRemoveClassRefactoringTest',
	#superclass : 'RBAbstractTransformationTest',
	#category : 'Refactoring-Transformations-Tests-Test',
	#package : 'Refactoring-Transformations-Tests',
	#tag : 'Test'
}

{ #category : 'accessing' }
RBRemoveClassRefactoringTest class >> defaultTimeLimit [
	^20 seconds
]

{ #category : 'tests' }
RBRemoveClassRefactoringTest >> testCanRemoveAReferencedClassNotHavingReferenceInTheModel [

	| refactoring package |
	package := RBPackageEnvironment packageName:
		           RBFooDummyLintRuleTest1 packageName.
	model := RBNamespace onEnvironment: package.
	"here the model only contains classes and there is no reference to RBTransformationDummyRuleTest1 and it is a subclass."
	
	refactoring := ReRemoveClassRefactoring
		               model: model
		               classNames: { RBTransformationDummyRuleTest1 name }.
	"We can use a direct reference here because we want to check in particular that THIS reference is not taken 
	into account by the preconditions (They should not escape the model by directly using Pharo metamodel."
	

	self
		shouldnt: [ refactoring generateChanges ]
		raise: RBRefactoringError.

	self assert:
		(refactoring model classNamed: #RBTransformationDummyRuleTest1) isNil
]

{ #category : 'tests - environment' }
RBRemoveClassRefactoringTest >> testCanRemoveUnreferencedClassUsingLimitedEnvironmentButReferencedElsewhere [

	| refactoring package |
	package := RBPackageEnvironment packageName: RBFooDummyLintRuleTest1 packageName.
	model := RBNamespace onEnvironment: package.
	"here the model only contains classes and there is no reference to RBTransformationDummyRuleTest1 and it is a subclass."
	refactoring := ReRemoveClassRefactoring 
							model: model 
							classNames: { RBTransformationDummyRuleTest1 name }.
	"Pay attention that we need a direct reference outside of the data for testing package."

	self
		shouldnt: [ refactoring generateChanges ]
		raise: RBRefactoringError.

	self assert:
		(refactoring model classNamed: #RBTransformationDummyRuleTest1) isNil
]

{ #category : 'tests - environment' }
RBRemoveClassRefactoringTest >> testCanRemoveUnreferencedClassWithFullEnvironment [

	| refactoring |
	model := RBNamespace onEnvironment: RBBrowserEnvironment new .
	refactoring := ReRemoveClassRefactoring
		               model: model
		               classNames: { 'RBUnusedRootClass' asSymbol }.
	"Pay attention that we do not want to create a direct reference."

	self
		shouldnt: [ refactoring generateChanges ]
		raise: RBRefactoringError.

	self assert: (refactoring model classNamed: 'RBUnusedRootClass' asSymbol) isNil
]

{ #category : 'tests - failures' }
RBRemoveClassRefactoringTest >> testFailureRaisesRBRefactoringErrorWhenRemovingNonEmptySuperclass [

	| class |
	class := ('RBTransformation' , 'RuleTestData1') asSymbol.
	self shouldWarn:
		(ReRemoveClassRefactoring model: model classNames: { class })
]

{ #category : 'tests - failures' }
RBRemoveClassRefactoringTest >> testFailureRemoveClassWithBadNameRaisesRBRefactoringError [

	self shouldFail: (ReRemoveClassRefactoring
			 model: model
			 classNames: { #NonExistantClassName })
]

{ #category : 'tests - preconditions' }
RBRemoveClassRefactoringTest >> testPreconditionHasNoReferencesWithClassesWithReferencesBetweenThem [

	| refact classes |
	classes := RBClassEnvironment classes: { RBSharedPoolForTestData2 . RBRemoveClassRefactoringTest }.
	model := RBNamespace onEnvironment: classes.
	
	refact := ReRemoveClassRefactoring 
					model: model 
					classNames: { #RBSharedPoolForTestData2 . #RBRemoveClassRefactoringTest }.
	"RBSharedPoolForTestData2 refers to RBRemoveClassRefactoringTest and nobody else refers to them!"
	refact prepareForExecution.
	
	self assert: refact preconditionHaveNoReferences check
]

{ #category : 'tests' }
RBRemoveClassRefactoringTest >> testPreconditionNotEmptyClass [

	| refactoring  package |
   package := RBPackageEnvironment packageName: RBFooDummyLintRuleTest1 packageName.
	model := RBNamespace onEnvironment: package.
	refactoring := ReRemoveClassRefactoring 
							model: model 
							classNames: { ('RBTransformation' , 'RuleTestData1') asSymbol}. 
	refactoring prepareForExecution.
	
	self deny: refactoring preconditionEmptyClasses check.
	self deny: refactoring preconditionHaveNoSubclasses check
	
	
]

{ #category : 'tests' }
RBRemoveClassRefactoringTest >> testRemoveAClassAndTheirSubclass [

	| aRefactoring package |
	package := RBPackageEnvironment packageName: RBFooDummyLintRuleTest1 packageName.
	model := RBNamespace onEnvironment: package.
	aRefactoring := ReRemoveClassRefactoring
			 model: model
			 classNames: { #RBSharedPoolForTestData2 . #RBSharedPoolForTestData1 }.

	self proceedThroughWarning: [ aRefactoring generateChanges ].

	self deny: (model includesClassNamed: #RBSharedPoolForTestData2).
	self deny: (model includesClassNamed: #RBSharedPoolForTestData1)
]

{ #category : 'tests - environment' }
RBRemoveClassRefactoringTest >> testRemoveAClassAndTheirSubclass2UsingAlimitedEnvironment [
	"This test verifies that the preconditions do not escape the metamodel."

	| aRefactoring package |
	package := RBPackageEnvironment packageName:
		           RBFooDummyLintRuleTest1 packageName.
	model := RBNamespace onEnvironment: package.
	
	aRefactoring := ReRemoveClassRefactoring
			 model: model
			 classNames: {RBFooDummyLintRuleTest1 name . RBFooDummyLintRuleTest1 subclasses first name }.

	self proceedThroughWarning: [ aRefactoring generateChanges ].

	self deny: (model includesClassNamed: RBFooDummyLintRuleTest1 name).
	self deny: (model includesClassNamed: RBFooDummyLintRuleTest1 subclasses first name)
]

{ #category : 'tests' }
RBRemoveClassRefactoringTest >> testRemoveClassesWithReferencesBetweenThem [

	| aRefactoring package |
	package := RBClassEnvironment classes:
		           { RBSharedPoolForTestData1 . RBSharedPoolForTestData2 . RBAbstractTransformationTest . RBRemoveClassRefactoringTest }.
	model := RBNamespace onEnvironment: package.
	aRefactoring := ReRemoveClassRefactoring
			 model: model
			 classNames: { #RBSharedPoolForTestData2 . #RBRemoveClassRefactoringTest }.

	aRefactoring generateChanges.

	self deny: (model includesClassNamed: #RBRemoveClassRefactoringTest).
	self deny: (model includesClassNamed: #RBSharedPoolForTestData2)
]

{ #category : 'tests' }
RBRemoveClassRefactoringTest >> testRemovingAnEmptyNonLeafClassReparent [

	| refactoring  package class subclasses superRoot |
   package := RBPackageEnvironment packageName: RBFooDummyLintRuleTest1 packageName.
	model := RBNamespace onEnvironment: package.
	refactoring := ReRemoveClassRefactoring 
							model: model 
							classNames: { #MyClassB}.
	refactoring prepareForExecution.
	
	class := (refactoring model classNamed: #MyClassB).
	superRoot := class superclass.
	self assert: class isNotNil.
	self assert: class isEmptyClass.
	subclasses := class subclasses.

	self assert: refactoring preconditionHaveNoSubclasses check.
	self assert: refactoring preconditionEmptyClasses check.
	"It is empty but it has subclasses so this is ok they will be reparented
	"

	self
		shouldnt: [ refactoring generateChanges ]
		raise: RBRefactoringError.

	self deny:
		(refactoring model includesClassNamed: #MyClassB).
		
	subclasses do: [ :each | 
			self assert: (refactoring model includesClassNamed: each name).
			self assert: superRoot equals: each superclass.
		]
]

{ #category : 'tests' }
RBRemoveClassRefactoringTest >> testRemovingAnNonEmptyLeafClassIsAllowed [

	| refactoring  package sup |
   package := RBPackageEnvironment packageName: RBFooDummyLintRuleTest1 packageName.
	model := RBNamespace onEnvironment: package.
	refactoring := ReRemoveClassRefactoring 
							model: model 
							classNames: { 'MyClassNonEmptyLeafUnused' asSymbol}.
	refactoring prepareForExecution.
	
	sup := (refactoring model classNamed: 'MyClassNonEmptyLeafUnused' asSymbol).
	self assert: sup isNotNil.
	self deny: sup isEmptyClass.
	
	self assert: refactoring preconditionHaveNoSubclasses check | refactoring preconditionEmptyClasses check.
	"It is not empty but it is a leaf so this is ok
	"
	self
		shouldnt: [ self proceedThroughWarning: [ refactoring generateChanges ] ]
		raise: RBRefactoringError.

	self deny:
		(refactoring model includesClassNamed: 'MyClassNonEmptyLeafUnused' asSymbol) 
]

{ #category : 'tests - failures' }
RBRemoveClassRefactoringTest >> testShouldWarnWhenRemovingClassWithReferences [

	self shouldWarn: 
		(ReRemoveClassRefactoring
			 model: model
			 classNames: { #RBBasicLintRuleTestData })
]
