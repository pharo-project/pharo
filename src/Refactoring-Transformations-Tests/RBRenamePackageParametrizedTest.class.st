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
	"RGPackage is the old name of RGPackageDefinition: manifests written before still use it.
	The name of the manifest is a string here, because renaming a class also changes the symbols that name it."

	<ignoreNotImplementedSelectors: #( ruleTestV1FalsePositive )>
	| package manifest source refactoring undo |
	package := self packageOrganizer ensurePackage: #'Refactoring-Banned'.
	[
	manifest := self class classInstaller make: [ :builder |
		            builder
			            name: 'ManifestRefactoringBanned' asSymbol;
			            superclass: PackageManifest;
			            package: #'Refactoring-Banned' ].
	source := 'ruleTestV1FalsePositive
	^ #( #(#(#RGPackageDefinition #(#''Refactoring-Banned'')) #''2025'') #(#(#RGPackage #(#''Refactoring-Banned'')) #''2018'') )'.
	manifest class compile: source.

	refactoring := self createRefactoringWithModel: self modelOnWholeImage andArguments: { #'Refactoring-Banned'. #'Refactoring-Renamed' }.
	self executeRefactoring: refactoring.
	undo := refactoring changes execute.
	self assert: package name equals: #'Refactoring-Renamed'.
	self
		assert: manifest ruleTestV1FalsePositive
		equals: #( #( #( #RGPackageDefinition #( #'Refactoring-Renamed' ) ) #'2025' ) #( #( #RGPackage #( #'Refactoring-Renamed' ) ) #'2018' ) ).

	undo execute.
	self assert: package name equals: #'Refactoring-Banned'.
	self assert: (manifest class >> #ruleTestV1FalsePositive) sourceCode equals: source ] ensure: [ package removeFromSystem ]
]
