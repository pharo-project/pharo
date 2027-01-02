"
Baseline managing the Athens project for the Pharo bootstrap. BaselineOfAthensMorphic draws morphs with it.

Load type: 
- linear
"
Class {
	#name : 'BaselineOfAthens',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfAthens',
	#package : 'BaselineOfAthens'
}

{ #category : 'baselines' }
BaselineOfAthens >> baseline: spec [

	<baseline>
	spec
		for: #common
		do: [ "Dependencies"
			spec
				baseline: 'Display';
				baseline: 'Fonts' with: [ spec loads: 'Core' ];
				baseline: 'FreeType' with: [ spec loads: 'Core' ];
				baseline: 'MorphicCore' with: [ spec loads: 'System-Caching' ];
				baseline: 'UnifiedFFI' with: [ spec loads: 'minimal' ];
				baseline: 'ZincCharacterEncoding' with: [ spec loads: 'Core' ].

			"Packages"
			spec
				package: 'Athens-Core' with: [ spec requires: #( 'Display' 'MorphicCore' ) ];
				package: 'Athens-Core-Tests' with: [ spec requires: 'Athens-Core' ];
				package: 'Athens-Text' with: [ spec requires: #( 'Athens-Core' 'FreeType' ) ];
				package: 'Athens-Cairo' with: [ spec requires: #( 'Athens-Core' 'Fonts' 'UnifiedFFI' 'ZincCharacterEncoding' ) ];
				package: 'Athens-Cairo-Tests' with: [ spec requires: #( 'Athens-Cairo' 'Athens-Core-Tests' ) ].

			"Groups"
			spec
				group: 'Core' with: #( 'Cairo-core' 'Athens-Text' );
				group: 'Cairo-core' with: #( 'Athens-Core' 'Athens-Cairo' );
				group: 'Tests' with: #( 'Core' 'Athens-Core-Tests' 'Athens-Cairo-Tests' ) ]
]
