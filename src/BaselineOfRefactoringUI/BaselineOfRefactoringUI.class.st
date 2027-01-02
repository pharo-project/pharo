Class {
	#name : 'BaselineOfRefactoringUI',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfRefactoringUI',
	#package : 'BaselineOfRefactoringUI'
}

{ #category : 'baselines' }
BaselineOfRefactoringUI >> baseline: spec [

	<baseline>
	spec for: #common do: [
			spec
				baseline: 'Commander2' with: [ spec loads: #( 'ui' ) ];
				baseline: 'Refactoring' with: [ spec loads: #( 'Core' ) ];
				baseline: 'Scopes' with: [ spec loads: #( 'Core' ) ];
				baseline: 'UIInfrastructure'.
			self newTools: spec.
			self spec2: spec.

			spec
				package: 'Refactoring-UI' with: [ spec requires: #( 'Commander2' 'NewTools' 'Refactoring' 'Scopes' 'Spec2' 'UIInfrastructure' ) ];
				package: 'Refactoring-UI-Tests' with: [ spec requires: #( 'Refactoring-UI' ) ].

			spec
				group: 'Core' with: #( 'Refactoring-UI' );
				group: 'Tests' with: #( 'Refactoring-UI-Tests' ) ]
]

{ #category : 'external projects' }
BaselineOfRefactoringUI >> newTools: spec [

	spec baseline: 'NewTools' with: [
			spec
				repository: (self class environment
						 at: #BaselineOfPharo
						 ifPresent: [ :baseline | baseline newToolsRepository ]
						 ifAbsent: [ 'github://pharo-spec/NewTools:Pharo15/src' ]);
				loads: #( 'NewTools-Core' ) ]
]

{ #category : 'external projects' }
BaselineOfRefactoringUI >> spec2: spec [

	spec baseline: 'Spec2' with: [
			spec
				repository: (self class environment
						 at: #BaselineOfPharo
						 ifPresent: [ :baseline | baseline specRepository ]
						 ifAbsent: [ 'github://pharo-spec/Spec:Pharo15/src' ]);
				loads: #( 'Code' ) ]
]
