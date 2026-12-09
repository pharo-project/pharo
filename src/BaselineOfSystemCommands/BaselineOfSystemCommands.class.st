Class {
	#name : 'BaselineOfSystemCommands',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfSystemCommands',
	#package : 'BaselineOfSystemCommands'
}

{ #category : 'baselines' }
BaselineOfSystemCommands >> baseline: spec [

	<baseline>
	| repository |
	repository := self packageRepositoryURLForSpec: spec.
	spec for: #common do: [
			spec
				baseline: 'Commander2' with: [ spec repository: repository ];
				baseline: 'TestRunner' with: [
					spec
						repository: repository;
						loads: 'Core' ].
			spec
				package: #'Calypso-Commands' with: [ spec requires: #( 'Commander2' ) ];
				package: #'Calypso-Commands-Tests' with: [ spec requires: #( #'Calypso-Commands' ) ];
				package: #'SystemCommands-RefactoringSupport' with: [ spec requires: #( #'Calypso-Commands' ) ];
				package: #'SystemCommands-ClassCommands' with: [ spec requires: #( #'SystemCommands-RefactoringSupport' #'Calypso-Commands' ) ];
				package: #'SystemCommands-MessageCommands' with: [ spec requires: #( #'SystemCommands-RefactoringSupport' #'Calypso-Commands' ) ];
				package: #'SystemCommands-MessageCommands-Tests' with: [ spec requires: #( 'SystemCommands-MessageCommands' ) ];
				package: #'SystemCommands-MethodCommands' with: [ spec requires: #( #'SystemCommands-RefactoringSupport' #'Calypso-Commands' ) ];
				package: #'SystemCommands-MethodCommands-Tests' with: [ spec requires: #( #'SystemCommands-MethodCommands' #'SystemCommands-SourceCodeCommands' ) ];
				package: #'SystemCommands-ClassCommands-Tests' with: [ spec requires: #( #'SystemCommands-ClassCommands' ) ];
				package: #'SystemCommands-PackageCommands' with: [ spec requires: #( #'Calypso-Commands' ) ];
				package: #'SystemCommands-PackageCommands-Tests' with: [ spec requires: #( #'SystemCommands-PackageCommands' ) ];
				package: #'SystemCommands-SourceCodeCommands' with: [ spec requires: #( #'SystemCommands-RefactoringSupport' #'Calypso-Commands' 'TestRunner' ) ];
				package: #'SystemCommands-VariableCommands' with: [ spec requires: #( #'SystemCommands-RefactoringSupport' #'Calypso-Commands' ) ];
				package: #'SystemCommands-RefactoringSupport-Tests' with: [ spec requires: #( #'SystemCommands-RefactoringSupport' ) ] ]
]
