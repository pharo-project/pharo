Class {
	#name : 'BaselineOfUnifiedFFI',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfUnifiedFFI',
	#package : 'BaselineOfUnifiedFFI'
}

{ #category : 'baselines' }
BaselineOfUnifiedFFI >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec baseline: 'OSEnvironments' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				loads: #( 'Core' ) ].
		spec baseline: 'OSEnvironmentsTests' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				className: 'BaselineOfOSEnvironments';
				loads: #( 'Tests' ) ].

		spec
			package: 'UnifiedFFI' with: [ spec requires: #( 'OSEnvironments' ) ];
			package: 'UnifiedFFI-Tests' with: [ spec requires: #( 'UnifiedFFI' ) ].

		spec
			group: 'default' with: #( 'core' );
			group: 'minimal' with: #( 'UnifiedFFI' 'OSEnvironments' );
			group: 'core' with: #( 'minimal' 'UnifiedFFI-Tests' 'OSEnvironmentsTests' ) ]
]
