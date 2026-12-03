"
This baseline is used to store information about Monticello packages. It is not directly used for the packages loading during bootstrap.
"
Class {
	#name : 'BaselineOfZincHTTP',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfZincHTTP',
	#package : 'BaselineOfZincHTTP'
}

{ #category : 'baselines' }
BaselineOfZincHTTP >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec baseline: 'Network' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				loads: #( 'Core' ) ].
		spec baseline: 'Compression' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				loads: #( 'Core' ) ].
		spec baseline: 'Random' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				loads: #( 'Core' ) ].

		spec
			package: 'Zinc-HTTP' with: [ spec requires: #( 'Network' 'Compression' 'Random' 'Zinc-Resource-Meta-Core' ) ];
			package: 'Zinc-HTTP-Examples' with: [ spec requires: #( 'Zinc-HTTP' 'Zinc-Resource-Meta-Core' ) ];
			package: 'Zinc-Resource-Meta-Core';
			package: 'Zinc-Resource-Meta-Tests' with: [ spec requires: #( 'Zinc-HTTP' 'Zinc-Resource-Meta-Core' ) ];
			package: 'Zinc-Tests' with: [ spec requires: #( 'Zinc-HTTP' 'Zinc-Resource-Meta-Core' 'Zinc-Resource-Meta-Tests' ) ].

		spec
			group: 'Core' with: #( 'Zinc-HTTP' 'Zinc-Resource-Meta-Core' );
			"The examples hold SUnit tests, so they stay out of Core"group: 'Examples' with: #( 'Zinc-HTTP-Examples' );
			group: 'Tests' with: #( 'Zinc-Tests' 'Zinc-Resource-Meta-Tests' ) ]
]
