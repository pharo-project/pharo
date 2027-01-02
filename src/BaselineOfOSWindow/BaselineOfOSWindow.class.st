Class {
	#name : 'BaselineOfOSWindow',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfOSWindow',
	#package : 'BaselineOfOSWindow'
}

{ #category : 'baselines' }
BaselineOfOSWindow >> baseline: spec [
	<baseline>
	spec for: #'common' do: [
		spec
			baseline: 'FreeType' with: [ spec loads: 'Core' ];
			baseline: 'MorphicWidgets';
			baseline: 'UnifiedFFI' with: [ spec loads: 'minimal' ];
			"After MorphicWidgets: Athens-Core uses System-Caching"
			baseline: 'Athens' with: [ spec loads: 'Cairo-core' ].

		spec
			package: 'OSWindow-Core' with: [ spec requires: #( 'FreeType' 'MorphicWidgets' 'UnifiedFFI' ) ];
			package: 'OSWindow-SDL2' with: [ spec requires: #( 'OSWindow-Core' 'Athens' ) ];
			package: 'OSWindow-SDL2-Examples' with: [ spec requires: 'OSWindow-SDL2' ];
			package: 'OSWindow-Tests' with: [ spec requires: 'OSWindow-SDL2' ].
		spec 
			group: 'Core' with: #('OSWindow-Core' 'OSWindow-SDL2' 'OSWindow-SDL2-Examples');
			group: 'Tests' with: #('OSWindow-Tests');
			group: 'default' with: #('Core' 'Tests') ]
]
