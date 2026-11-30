"
This baseline is used to store information about Monticello packages. It is not directly used for the packages loading during bootstrap.
"
Class {
	#name : 'BaselineOfCompression',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfCompression',
	#package : 'BaselineOfCompression'
}

{ #category : 'baselines' }
BaselineOfCompression >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec
			package: 'Compression';
			package: 'Compression-Tests'.

		spec
			group: 'Core' with: #( 'Compression' );
			group: 'Tests' with: #( 'Compression-Tests' ) ]
]
