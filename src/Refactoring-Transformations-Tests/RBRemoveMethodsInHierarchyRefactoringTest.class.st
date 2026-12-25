Class {
	#name : 'RBRemoveMethodsInHierarchyRefactoringTest',
	#superclass : 'RBAbstractTransformationTest',
	#category : 'Refactoring-Transformations-Tests-Test',
	#package : 'Refactoring-Transformations-Tests',
	#tag : 'Test'
}

{ #category : 'tests - failures' }
RBRemoveMethodsInHierarchyRefactoringTest >> testFailureRemoveNonExistantMethod [

	self shouldFail: (ReRemoveMethodsInHierarchyRefactoring
			 selectors: #( #nonExistingMethod )
			 from: RBBasicLintRuleTestData)
]

{ #category : 'tests - failures' }
RBRemoveMethodsInHierarchyRefactoringTest >> testFailureRemoveReferenced [

	self shouldWarn: (ReRemoveMethodsInHierarchyRefactoring
				 model: model
				 selectors: #( #checkClass: )
				 from: RBBasicLintRuleTestData)
]

{ #category : 'tests' }
RBRemoveMethodsInHierarchyRefactoringTest >> testRemoveMethod [
	| refactoring selectors |
	selectors := Array with: 'msg4' asSymbol.
	refactoring := ReRemoveMethodsInHierarchyRefactoring model: model selectors: selectors from: RBSharedPoolForTestData.
	self assert: ((refactoring model classNamed: #RBSharedPoolForTestData) directlyDefinesMethod: selectors first).
	self assert: ((refactoring model classNamed: #RBSharedPoolForTestData1) directlyDefinesMethod: selectors first).
	self assert: ((refactoring model classNamed: #RBSharedPoolForTestData2) directlyDefinesMethod: selectors first).
	refactoring generateChanges.
	self deny: ((refactoring model classNamed: #RBSharedPoolForTestData) directlyDefinesMethod: selectors first).
	self deny: ((refactoring model classNamed: #RBSharedPoolForTestData1) directlyDefinesMethod: selectors first).
	self deny: ((refactoring model classNamed: #RBSharedPoolForTestData2) directlyDefinesMethod: selectors first)
]

{ #category : 'tests' }
RBRemoveMethodsInHierarchyRefactoringTest >> testRemoveMethodKeepsMethodsOfTraits [
	"RBRefactoringTestTraitUser gets #c from its trait, so there is nothing to remove in the class."

	| refactoring |
	model := RBNamespace onEnvironment: (RBClassEnvironment classes: {
					          Object.
					          RBRefactoringTestTraitUser }).
	(model classNamed: #Object) compile: 'c ^ 1' classified: #( #accessing ).
	refactoring := ReRemoveMethodsInHierarchyRefactoring model: model selectors: #( #c ) from: #Object.
	refactoring removeMethodChanges.

	self deny: ((model classNamed: #Object) directlyDefinesMethod: #c).
	self assert: ((model classNamed: #RBRefactoringTestTraitUser) directlyDefinesMethod: #c)
]

{ #category : 'tests' }
RBRemoveMethodsInHierarchyRefactoringTest >> testRemoveMethodsOfAClassAndItsSubclass [
	"#msg4 is defined in RBSharedPoolForTestData and in its two subclasses: each one should be removed once."

	| refactoring |
	refactoring := ReRemoveMethodsInHierarchyRefactoring classSelectorMapping: {
			               (RBSharedPoolForTestData -> #msg4).
			               (RBSharedPoolForTestData1 -> #msg4) }.
	refactoring removeMethodChanges.

	self assert: refactoring changes changes size equals: 3
]
