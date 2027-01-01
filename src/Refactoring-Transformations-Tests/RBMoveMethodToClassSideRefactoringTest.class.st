Class {
	#name : 'RBMoveMethodToClassSideRefactoringTest',
	#superclass : 'RBAbstractTransformationTest',
	#category : 'Refactoring-Transformations-Tests-Test',
	#package : 'Refactoring-Transformations-Tests',
	#tag : 'Test'
}

{ #category : 'tests' }
RBMoveMethodToClassSideRefactoringTest >> testFailureCompositeMoveDetectsExistingMethodUpFront [
	"Moving m1 and m2 together, with m2 already on the class side: the conflict is found before any change and nothing is moved, not even m1"

	| composite metaclass |
	metaclass := model classNamed: RBClassDataForRefactoringTest name , ' class'.
	metaclass compile: 'threeElementPoint ^ self new' classified: { #example }.
	composite := ReCompositeRefactoring new
		model: model;
		refactorings: ({ RBClassDataForRefactoringTest >> #caller. RBClassDataForRefactoringTest >> #threeElementPoint } collect: [ :m |
			ReMoveMethodToClassSideRefactoring model: model method: m class: m origin ]).
	self assert: composite failedBreakingChangePreconditions size equals: 1.
	self should: [ composite generateChanges ] raise: RBRefactoringWarning.
	self deny: (metaclass directlyDefinesMethod: #caller).
	self assert: ((model classNamed: RBClassDataForRefactoringTest name) directlyDefinesMethod: #caller)
]

{ #category : 'tests - failures' }
RBMoveMethodToClassSideRefactoringTest >> testFailureExistsMethodInClassSide [

	| method aMetaClass refactoring |
	method := RBClassDataForRefactoringTest >> ('threeElement' , 'Point') asSymbol.
	refactoring := ReMoveMethodToClassSideRefactoring
		               method: method
		               class: RBClassDataForRefactoringTest.
	model := refactoring model.
	
	aMetaClass := model classNamed: RBClassDataForRefactoringTest name , ' class'.
	
	aMetaClass
		compile: 'threeElementPoint ^ self new'
		classified: { #example }.

	self 
		should: [ refactoring checkBreakingChangePreconditions ]
		raise: RBRefactoringWarning
]

{ #category : 'tests - failures' }
RBMoveMethodToClassSideRefactoringTest >> testMoveMethodToClassSideIsOk [

	| method refactoring changes |
	method := RBClassDataForRefactoringTest >> ('threeElement' , 'Point') asSymbol.
	refactoring := ReMoveMethodToClassSideRefactoring
		               method: method
		               class: RBClassDataForRefactoringTest.
	changes := refactoring generateChanges changes.
	self assert: changes size equals: 3
	

]
