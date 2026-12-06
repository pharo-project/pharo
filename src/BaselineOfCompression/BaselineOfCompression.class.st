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
			package: 'System-Hashing';
			package: 'Compression' with: [ spec requires: #( 'System-Hashing' ) ];
			package: 'FileSystem-Zip' with: [ spec requires: #( 'Compression' ) ];
			package: 'Compression-Tests' with: [ spec requires: #( 'Compression' 'FileSystem-Zip' ) ].

		spec
			group: 'Core' with: #( 'Compression' 'FileSystem-Zip' );
			group: 'Tests' with: #( 'Compression-Tests' ) ]
]
