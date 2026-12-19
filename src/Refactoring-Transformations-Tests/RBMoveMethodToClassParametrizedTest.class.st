Class {
	#name : 'RBMoveMethodToClassParametrizedTest',
	#superclass : 'RBAbstractRefactoringTest',
	#category : 'Refactoring-Transformations-Tests-Parametrized',
	#package : 'Refactoring-Transformations-Tests',
	#tag : 'Parametrized'
}

{ #category : 'building suites' }
RBMoveMethodToClassParametrizedTest class >> testParameters [
	^ ParametrizedTestMatrix new
		addCase: { #rbClass -> ReMoveMethodToClassRefactoring };
		addCase: { #rbClass -> RBMoveMethodToClassTransformation };
		yourself
]

{ #category : 'accessing' }
RBMoveMethodToClassParametrizedTest >> constructor [
	^ #model:method:class:
]

{ #category : 'tests - failures' }
RBMoveMethodToClassParametrizedTest >> testFailureMethodAlreadyDefined [

	| method targetClass sourceClass |
	sourceClass := model classNamed: #RBTransformationRuleTestData1.
	targetClass := model classNamed: #RBFooLintRuleTestData.
	method := (sourceClass methodFor: #foo) compiledMethod.
	"refactoring will raise warning, so we proceed and test if the change was performed in the model"
	self proceedThroughWarning: [
		(self createRefactoringWithArguments: { model . method . targetClass }) generateChanges].
	self deny: (sourceClass definesMethod: #foo).
	self assert: (targetClass methodFor: #foo) source equals: 'foo' , String newLine , String tab , '^ foo'
	
]

{ #category : 'tests' }
RBMoveMethodToClassParametrizedTest >> testMoveMethodCopiesSourceAndProtocol [

	| method sourceClass targetClass |
	sourceClass := model classNamed: #RBClassDataForRefactoringTest.
	targetClass := model classNamed: #RBFooLintRuleTestData.
	method := RBClassDataForRefactoringTest >> #threeElementPoint.
	(self createRefactoringWithArguments: { model . method . targetClass }) generateChanges.
	self deny: (sourceClass directlyDefinesMethod: #threeElementPoint).
	self assert: (targetClass sourceCodeFor: #threeElementPoint) equals: method sourceCode.
	self assert: (targetClass protocolsFor: #threeElementPoint) first equals: method protocolName
]
