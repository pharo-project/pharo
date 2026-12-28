Class {
	#name : 'RBRenamePackageParametrizedTest',
	#superclass : 'RBAbstractRefactoringTest',
	#category : 'Refactoring-Transformations-Tests-Parametrized',
	#package : 'Refactoring-Transformations-Tests',
	#tag : 'Parametrized'
}

{ #category : 'building suites' }
RBRenamePackageParametrizedTest class >> testParameters [
	^ ParametrizedTestMatrix new
		addCase: { #rbClass -> ReRenamePackageRefactoring };
		addCase: { #rbClass -> RBRenamePackageTransformation };
		yourself
]

{ #category : 'accessing' }
RBRenamePackageParametrizedTest >> constructor [
	^ #rename:to:
]

{ #category : 'tests' }
RBRenamePackageParametrizedTest >> testFailPackageMissing [

	self shouldFail:
    	(self createRefactoringWithArguments:
        	{ #'Refactoring-Core-DoesNotExist'. #'Refactoring-Core-Renamed'})
]

{ #category : 'tests - failures' }
RBRenamePackageParametrizedTest >> testFailureExistingPackage [

	self shouldFail: (self createRefactoringWithArguments: { #'Refactoring-Core-Tests'. #'Refactoring-Changes-Tests' })
]

{ #category : 'tests - failures' }
RBRenamePackageParametrizedTest >> testFailureSameName [

	self shouldFail: (self createRefactoringWithArguments: { #'Refactoring-Core-Tests'. #'Refactoring-Core-Tests' })
]

{ #category : 'tests' }
RBRenamePackageParametrizedTest >> testRenamePackage [

	| refactoring aModel |
	refactoring := self createRefactoringWithModel: self modelOnWholeImage andArguments: { #'Refactoring-Core-Tests'. #'Refactoring-Core1-Tests' }.
	aModel := refactoring model.
	self executeRefactoring: refactoring.
	self assert: (aModel packageNamed: #'Refactoring-Core-Tests') isNil.
	self assert: (aModel packageNamed: #'Refactoring-Core1-Tests') isNotNil
]
