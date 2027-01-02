"
Baseline managing the packages that draw morphs with Athens, and the examples of Athens.

Load type: 
- linear
"
Class {
	#name : 'BaselineOfAthensMorphic',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfAthensMorphic',
	#package : 'BaselineOfAthensMorphic'
}

{ #category : 'baselines' }
BaselineOfAthensMorphic >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec
			baseline: 'Athens' with: [ spec loads: 'Core' ];
			baseline: 'MorphicWidgets';
			baseline: 'MorphicDesktop' with: [ spec loads: 'Morphic-Desktop' ].

		spec
			package: 'Athens-Morphic' with: [ spec requires: #( 'Athens' 'MorphicWidgets' ) ];
			package: 'Athens-Morphic-Tests' with: [ spec requires: #( 'Athens-Morphic' 'MorphicDesktop' ) ];
			package: 'Athens-Examples' with: [ spec requires: #( 'Athens-Morphic' ) ].

		spec
			group: 'Core' with: #( 'Athens-Morphic' );
			group: 'Examples' with: #( 'Athens-Examples' );
			group: 'Tests' with: #( 'Athens-Morphic-Tests' ) ]
]
