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
				repository: (self packageRepositoryURLForSpec: spec);
				className: 'BaselineOfCompression';
				loads: #( 'Core' ) ].
		spec baseline: 'Compression-Tests' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				className: 'BaselineOfCompression';
				loads: #( 'Tests' ) ].

		spec baseline: 'Zinc' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				className: 'BaselineOfZincHTTP';
				loads: #( 'Core' ) ].

		spec baseline: 'Zodiac' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				loads: #( 'Core' ) ].

		spec baseline: 'Network' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				loads: #( 'Core' ) ].

		spec baseline: 'Random' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				loads: #( 'Core' ) ].
		spec baseline: 'RandomTests' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				className: 'BaselineOfRandom';
				loads: #( 'Tests' ) ].

		spec
			package: 'Ring-Definitions-Core';
			package: 'Ring-OldChunkImporter' with: [ spec requires: #( 'Ring-Definitions-Core' ) ];
			package: 'Jobs';
			package: 'Jobs-Tests';
			package: 'Monticello' with: [ spec requires: #( 'Zinc' 'Compression' ) ];
			package: 'Monticello-Model';
			package: 'MonticelloFileTree-Core';
			package: 'MonticelloRemoteRepositories' with: [ spec requires: #( 'Zinc' 'Compression' 'Zodiac' ) ];
			package: 'Monticello-Tests';
			package: 'MonticelloMocks';
			package: 'STON-Core';
			package: 'Ring-Definitions-Monticello';
			package: 'Ring-Definitions-Core-Tests';
			package: 'Ring-Definitions-Monticello-Tests';
			package: 'Ring-Definitions-Tests-Containers';
			package: 'Network-MIME' with: [ spec requires: #( 'Zinc' ) ].

		spec
			group: 'Core'
			with:
				#( 'Ring-Definitions-Core' 'Ring-OldChunkImporter' 'Jobs' 'Random' 'Monticello-Model' 'Monticello' 'STON-Core' 'MonticelloFileTree-Core'
				   'Ring-Definitions-Monticello' );
			group: 'RemoteRepositories' with: #( 'Network' 'Network-MIME' 'MonticelloRemoteRepositories' );
			group: 'Tests'
			with: #( 'Compression-Tests' 'Jobs-Tests' 'RandomTests' 'Ring-Definitions-Core-Tests' 'Monticello-Tests' 'MonticelloMocks'
				   'Ring-Definitions-Monticello-Tests' 'Ring-Definitions-Tests-Containers' ) ]
]
