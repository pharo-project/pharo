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
		spec
			package: 'Zinc-HTTP';
			package: 'Zinc-HTTP-Examples';
			package: 'Zinc-Resource-Meta-Core';
			package: 'Zinc-Resource-Meta-Tests';
			package: 'Zinc-Tests'.

		spec
			group: 'Core' with: #( 'Zinc-HTTP' 'Zinc-HTTP-Examples' 'Zinc-Resource-Meta-Core' );
			group: 'Tests' with: #( 'Zinc-Tests' 'Zinc-Resource-Meta-Tests' ) ]
]
