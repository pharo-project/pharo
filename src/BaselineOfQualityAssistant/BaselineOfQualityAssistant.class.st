Class {
	#name : 'BaselineOfQualityAssistant',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfQualityAssistant',
	#package : 'BaselineOfQualityAssistant'
}

{ #category : 'baselines' }
BaselineOfQualityAssistant >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec
			baseline: 'Display' with: [ spec loads: #( 'Core' ) ];
			baseline: 'Manifest' with: [ spec loads: #( 'Core' ) ];
			baseline: 'MorphicCore';
			baseline: 'Refactoring' with: [ spec loads: #( 'Core' 'Critics' ) ];
			baseline: 'Settings'.
		spec
			package: 'Renraku'
			with: [ spec requires: #( 'Display' 'Manifest' 'MorphicCore' 'Refactoring' 'Settings' ) ];
			package: 'Renraku-CLI' with: [ spec requires: #( 'Renraku' ) ];
			package: 'Renraku-Tests' with: [ spec requires: #( 'Renraku' ) ].
		spec
			group: 'Core' with: #( 'Renraku' 'Renraku-CLI' );
			group: 'Tests' with: #( 'Renraku-Tests' );
			group: 'default' with: #( 'Core' 'Tests' ) ]
]
