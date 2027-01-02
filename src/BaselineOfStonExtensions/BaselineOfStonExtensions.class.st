"
I load the support in STON of objects of other projects: colors, texts, sort functions, URLs and MIME types.

I am a separate baseline because STON does not need those projects.
"
Class {
	#name : 'BaselineOfStonExtensions',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfStonExtensions',
	#package : 'BaselineOfStonExtensions'
}

{ #category : 'baselines' }
BaselineOfStonExtensions >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec
			baseline: 'Ston' with: [ spec loads: #( 'Core' ) ];
			baseline: 'Display' with: [ spec loads: #( 'Colors' ) ];
			baseline: 'Fonts' with: [ spec loads: #( 'Text-Core' ) ];
			baseline: 'SortFunctions' with: [ spec loads: #( 'Core' ) ];
			baseline: 'ZincHTTP' with: [ spec loads: #( 'Zinc-Resource-Meta-Core' ) ].

		spec
			package: 'STON-Extensions' with: [ spec requires: #( 'Ston' 'Display' 'Fonts' 'SortFunctions' 'ZincHTTP' ) ];
			package: 'STON-Extensions-Tests' with: [ spec requires: #( 'STON-Extensions' ) ].

		spec
			group: 'Core' with: #( 'STON-Extensions' );
			group: 'Tests' with: #( 'STON-Extensions-Tests' );
			group: 'default' with: #( 'Core' 'Tests' ) ]
]
