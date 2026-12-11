"
I load the ZnEasy helpers that decode downloaded images into Forms. They need Display, which Zinc HTTP itself does not depend on.
"
Class {
	#name : 'BaselineOfZincHTTPGraphics',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfZincHTTPGraphics',
	#package : 'BaselineOfZincHTTPGraphics'
}

{ #category : 'baselines' }
BaselineOfZincHTTPGraphics >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec
			baseline: 'ZincHTTP' with: [ spec loads: #( 'Core' ) ];
			"ImageReadWriter is in Graphics-Files, part of the default group"
			baseline: 'Display' with: [ spec loads: #( 'default' ) ].

		spec
			package: 'Zinc-HTTP-Graphics' with: [ spec requires: #( 'ZincHTTP' 'Display' ) ];
			package: 'Zinc-HTTP-Graphics-Tests' with: [ spec requires: #( 'Zinc-HTTP-Graphics' ) ].

		spec
			group: 'Core' with: #( 'Zinc-HTTP-Graphics' );
			group: 'Tests' with: #( 'Zinc-HTTP-Graphics-Tests' ) ]
]
