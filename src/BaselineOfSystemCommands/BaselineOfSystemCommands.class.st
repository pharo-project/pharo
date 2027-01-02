Class {
	#name : 'BaselineOfSystemCommands',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfSystemCommands',
	#package : 'BaselineOfSystemCommands'
}

{ #category : 'baselines' }
BaselineOfSystemCommands >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec
			baseline: 'CalypsoNavigationModel' with: [ spec loads: #( 'Core' ) ];
			baseline: 'CalypsoSystemQueries' with: [ spec loads: #( 'Core' ) ];
			baseline: 'Commander2' with: [ spec loads: #( 'ui' ) ];
			baseline: 'Keymapping' with: [ spec loads: #( 'Core' ) ];
			baseline: 'MorphicDesktop';
			baseline: 'MorphicWidgets';
			baseline: 'NewTools' with: [ spec repository: self newToolsRepository; loads: #( 'NewTools-Core' ) ];
			baseline: 'Refactoring' with: [ spec loads: #( 'Core' ) ];
			baseline: 'RefactoringUI' with: [ spec loads: #( 'Core' ) ];
			baseline: 'Scopes' with: [ spec loads: #( 'Core' ) ];
			baseline: 'Spec2' with: [ spec repository: self specRepository; loads: #( 'Core' ) ];
			baseline: 'TestRunner' with: [ spec loads: #( 'Core' ) ].

		spec
			package: 'Calypso-Commands' with: [ spec requires: #( 'Commander2' 'Keymapping' 'MorphicWidgets' 'NewTools' 'Spec2' ) ];
			package: 'SystemCommands-RefactoringSupport' with: [ spec requires: #( 'Calypso-Commands' 'NewTools' 'Refactoring' 'Scopes' 'Spec2' ) ];
			package: 'SystemCommands-ClassCommands' with: [ spec requires: #( 'SystemCommands-RefactoringSupport' 'CalypsoSystemQueries' 'RefactoringUI' ) ];
			package: 'SystemCommands-MessageCommands' with: [ spec requires: #( 'SystemCommands-RefactoringSupport' 'RefactoringUI' ) ];
			package: 'SystemCommands-MethodCommands' with: [ spec requires: #( 'SystemCommands-RefactoringSupport' 'SystemCommands-MessageCommands' 'CalypsoSystemQueries' 'RefactoringUI' ) ];
			package: 'SystemCommands-PackageCommands' with: [
				spec requires: #( 'SystemCommands-RefactoringSupport' 'CalypsoNavigationModel' 'CalypsoSystemQueries' 'RefactoringUI' ) ];
			package: 'SystemCommands-SourceCodeCommands' with: [
				spec requires: #( 'SystemCommands-RefactoringSupport' 'MorphicDesktop' 'RefactoringUI' 'TestRunner' ) ];
			package: 'SystemCommands-VariableCommands' with: [ spec requires: #( 'SystemCommands-RefactoringSupport' 'CalypsoSystemQueries' 'RefactoringUI' ) ];
			package: 'Calypso-Commands-Tests' with: [ spec requires: #( 'Calypso-Commands' ) ];
			package: 'SystemCommands-ClassCommands-Tests' with: [ spec requires: #( 'SystemCommands-ClassCommands' 'CalypsoSystemQueries' ) ];
			package: 'SystemCommands-MessageCommands-Tests' with: [ spec requires: #( 'SystemCommands-MessageCommands' ) ];
			package: 'SystemCommands-MethodCommands-Tests' with: [
				spec requires: #( 'SystemCommands-MethodCommands' 'SystemCommands-SourceCodeCommands' 'CalypsoSystemQueries' ) ];
			package: 'SystemCommands-PackageCommands-Tests' with: [ spec requires: #( 'SystemCommands-PackageCommands' ) ];
			package: 'SystemCommands-RefactoringSupport-Tests' with: [ spec requires: #( 'SystemCommands-RefactoringSupport' 'RefactoringUI' ) ].

		spec
			group: 'Core' with: #( 'Calypso-Commands' 'SystemCommands-RefactoringSupport' 'SystemCommands-ClassCommands' 'SystemCommands-MessageCommands'
				   'SystemCommands-MethodCommands' 'SystemCommands-PackageCommands' 'SystemCommands-SourceCodeCommands' 'SystemCommands-VariableCommands' );
			group: 'Tests' with: #( 'Calypso-Commands-Tests' 'SystemCommands-ClassCommands-Tests' 'SystemCommands-MessageCommands-Tests'
				   'SystemCommands-MethodCommands-Tests' 'SystemCommands-PackageCommands-Tests' 'SystemCommands-RefactoringSupport-Tests' );
			group: 'default' with: #( 'Core' 'Tests' ) ]
]

{ #category : 'repository urls' }
BaselineOfSystemCommands >> newToolsRepository [

	^ self class environment
		  at: #BaselineOfPharo
		  ifPresent: [ :baseline | baseline newToolsRepository ]
		  ifAbsent: [ 'github://pharo-spec/NewTools:Pharo15/src' ]
]

{ #category : 'repository urls' }
BaselineOfSystemCommands >> specRepository [

	^ self class environment
		  at: #BaselineOfPharo
		  ifPresent: [ :baseline | baseline specRepository ]
		  ifAbsent: [ 'github://pharo-spec/Spec:Pharo15/src' ]
]
