Class {
	#name : 'BaselineOfEpicea',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfEpicea',
	#package : 'BaselineOfEpicea'
}

{ #category : 'baselines' }
BaselineOfEpicea >> baseline: spec [

	<baseline>
	spec for: #common do: [
			spec
				baseline: 'Athens' with: [ spec loads: #( 'Cairo-core' ) ];
				baseline: 'Fuel' with: [ spec loads: #( 'Core' ) ];
				baseline: 'MorphicWidgets';
				baseline: 'Refactoring' with: [ spec loads: #( 'Core' ) ].

			spec
				package: 'Ombu' with: [ spec requires: #( 'Fuel' ) ];
				package: 'Epicea' with: [ spec requires: #( 'Ombu' 'Refactoring' ) ];
				package: 'Hiedra' with: [ spec requires: #( 'Athens' ) ];
				package: 'Hiedra-Examples' with: [ spec requires: #( 'Hiedra' 'MorphicWidgets' ) ].

			spec
				package: 'Ombu-Tests' with: [ spec requires: #( 'Ombu' ) ];
				package: 'Epicea-Tests' with: [ spec requires: #( 'Epicea' ) ];
				package: 'Hiedra-Tests' with: [ spec requires: #( 'Hiedra' 'Hiedra-Examples' ) ].

			spec
				group: 'Browsers' with: #( 'Hiedra-Examples' );
				group: 'Tests' with: #( 'Ombu-Tests' 'Epicea-Tests' 'Hiedra-Tests' ) ]
]
