"
This baseline is used to store information about Monticello packages. It is not directly used for the packages loading during bootstrap.
"
Class {
	#name : 'BaselineOfMonticello',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfMonticello',
	#package : 'BaselineOfMonticello'
}

{ #category : 'accessing' }
BaselineOfMonticello class >> remoteRepositoriesPackageNames [

	^ self packagesOfGroupNamed: #RemoteRepositories
]

{ #category : 'baselines' }
BaselineOfMonticello >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec baseline: 'Compression' with: [
			spec
				className: 'BaselineOfCompression';
				loads: #( 'Core' ) ].
		spec baseline: 'Compression-Tests' with: [
			spec
				className: 'BaselineOfCompression';
				loads: #( 'Tests' ) ].

		spec baseline: 'Zinc' with: [
			spec
				className: 'BaselineOfZincHTTP';
				loads: #( 'Core' ) ].

		spec baseline: 'Zodiac' with: [ spec loads: #( 'Core' ) ].

		spec baseline: 'Network' with: [ spec loads: #( 'Core' ) ].

		spec baseline: 'Random' with: [ spec loads: #( 'Core' ) ].
		spec baseline: 'Ston' with: [ spec loads: #( 'Core' ) ].
		spec baseline: 'RandomTests' with: [
			spec
				className: 'BaselineOfRandom';
				loads: #( 'Tests' ) ].

		"Only for the tests"
		spec
			baseline: 'Traits' with: [ spec loads: #( 'Kernel-Traits' ) ];
			baseline: 'UIInfrastructure' with: [ spec loads: #( 'System-FileRegistry' ) ].

		spec
			package: 'Ring-Definitions-Core';
			package: 'Ring-OldChunkImporter' with: [ spec requires: #( 'Ring-Definitions-Core' ) ];
			package: 'Jobs';
			package: 'Jobs-Tests' with: [ spec requires: #( 'Jobs' ) ];
			package: 'Monticello'
			with: [ spec requires: #( 'Zinc' 'Compression' 'Random' 'Jobs' 'Monticello-Model' 'Ring-OldChunkImporter' ) ];
			package: 'Monticello-Model' with: [ spec requires: #( 'Ring-Definitions-Core' ) ];
			package: 'MonticelloFileTree-Core' with: [ spec requires: #( 'Random' 'Monticello' 'Monticello-Model' 'Ston' ) ];
			package: 'MonticelloRemoteRepositories'
			with: [ spec requires: #( 'Zinc' 'Compression' 'Zodiac' 'Network' 'Monticello' 'MonticelloFileTree-Core'
				   'Ston' ) ];
			package: 'MonticelloFileServices' with: [ spec requires: #( 'Monticello' 'UIInfrastructure' ) ];
			package: 'Monticello-Tests'
			with: [ spec requires: #( 'Monticello' 'MonticelloFileTree-Core' 'MonticelloRemoteRepositories' 'MonticelloFileServices' ) ];
			package: 'MonticelloMocks' with: [ spec requires: #( 'Monticello-Tests' ) ];
			package: 'Ring-Definitions-Monticello' with: [ spec requires: #( 'Monticello-Model' 'Ring-Definitions-Core' ) ];
			package: 'Ring-Definitions-Core-Tests' with: [ spec requires: #( 'Ring-Definitions-Core' 'Traits' ) ];
			package: 'Ring-Definitions-Monticello-Tests' with: [ spec requires: #( 'Ring-Definitions-Monticello' 'Traits' ) ];
			package: 'Ring-Definitions-Tests-Containers'.

		spec
			group: 'Core'
			with:
				#( 'Ring-Definitions-Core' 'Ring-OldChunkImporter' 'Jobs' 'Random' 'Monticello-Model' 'Monticello' 'Ston' 'MonticelloFileTree-Core'
				   'Ring-Definitions-Monticello' );
			group: 'RemoteRepositories' with: #( 'Network' 'MonticelloRemoteRepositories' );
			group: 'Tests'
			with: #( 'Compression-Tests' 'Jobs-Tests' 'RandomTests' 'Ring-Definitions-Core-Tests' 'Monticello-Tests' 'MonticelloMocks'
				   'Ring-Definitions-Monticello-Tests' 'Ring-Definitions-Tests-Containers' ) ]
]
