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

{ #category : 'tests' }
RBRenamePackageParametrizedTest >> testRenamePackageKeepsBannedCritiques [

	| package builder ban source refactoring undo |
	package := self packageOrganizer ensurePackage: #'Refactoring-Banned'.
	[
	builder := TheManifestBuilder ofPackage: package.
	builder
		installFalsePositiveOf: 'test' version: 0;
		addFalsePositive: package of: 'test' version: 0.
	ban := builder selectorFalsePositiveOf: 'test' version: 0.
	source := (builder manifest class >> ban) sourceCode.

	refactoring := self createRefactoringWithModel: self modelOnWholeImage andArguments: { #'Refactoring-Banned'. #'Refactoring-Renamed' }.
	self executeRefactoring: refactoring.
	undo := refactoring changes execute.
	self assert: package name equals: #'Refactoring-Renamed'.
	self assert: (builder isFalsePositive: package onRule: 'test' version: 0).

	undo execute.
	self assert: package name equals: #'Refactoring-Banned'.
	self assert: (builder manifest class >> ban) sourceCode equals: source ] ensure: [ package removeFromSystem ]
]

{ #category : 'tests' }
RBRenamePackageParametrizedTest >> testRenamePackageUpdatesOldManifest [
	"Manifests written before RGPackage was renamed RGPackageDefinition still use its old name."

	| package builder refactoring |
	package := self packageOrganizer ensurePackage: #'Refactoring-Banned'.
	[
	builder := TheManifestBuilder ofPackage: package.
	builder
		compileSelector: (builder selectorFalsePositiveOf: 'test' version: 0)
		returnValue: '#(#(#(#RGPackage #(#''Refactoring-Banned'')) #''2018-12-18T15:06:35+01:00''))'.

	refactoring := self createRefactoringWithModel: self modelOnWholeImage andArguments: { #'Refactoring-Banned'. #'Refactoring-Renamed' }.
	self executeRefactoring: refactoring.
	refactoring changes execute.
	self assert: (builder isFalsePositive: package onRule: 'test' version: 0) ] ensure: [ package removeFromSystem ]
]
