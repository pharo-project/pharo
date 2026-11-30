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
BaselineOfMonticello class >> corePackageNames [

	^ self packagesOfGroupNamed: #Core
]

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
				baseline: 'Compression';
				loads: #( 'Core' ) ].
		spec baseline: 'Compression-Tests' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				baseline: 'Compression';
				loads: #( 'Tests' ) ].

		spec baseline: 'Zinc' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				baseline: 'ZincHTTP';
				loads: #( 'Core' ) ].

		spec
			package: 'Ring-Definitions-Core';
			package: 'Ring-OldChunkImporter' with: [ spec requires: #( 'Ring-Definitions-Core' ) ];
			package: 'Jobs';
			package: 'Random-Core';
			package: 'System-Hashing';
			package: 'Monticello-Model';
			package: 'Monticello' with: [
				spec requires: #( 'Zinc' 'Compression' ) ];
			package: 'STON-Core';
			package: 'MonticelloFileTree-Core';
			package: 'Ring-Definitions-Monticello';
			package: 'Network-Kernel';
			package: 'Network-Protocols';
			package: 'Network-MIME' with: [
				spec requires: #( 'Zinc' ) ];
			package: 'MonticelloRemoteRepositories' with: [
				spec requires: #( 'Zinc' 'Compression' ) ];
			package: 'Zodiac-Core';
			package: 'Compression-Tests';
			package: 'Jobs-Tests';
			package: 'Random-Tests';
			package: 'Ring-Definitions-Core-Tests';
			package: 'Monticello-Tests';
			package: 'MonticelloMocks';
			package: 'Ring-Definitions-Monticello-Tests';
			package: 'Ring-Definitions-Tests-Containers'.

		spec
			group: 'Core'
			with:
				#( 'Ring-Definitions-Core' 'Ring-OldChunkImporter' 'Jobs' 'Random-Core' 'System-Hashing' 'Monticello-Model'
				   'Monticello' 'STON-Core' 'MonticelloFileTree-Core' 'Ring-Definitions-Monticello' );
			group: 'RemoteRepositories'
			with:
				#( 'Network-Kernel' 'Network-Protocols' 'Network-MIME' 'MonticelloRemoteRepositories'
				   'Zodiac-Core' );
			group: 'Tests'
			with: #( 'Compression-Tests' 'Jobs-Tests' 'Random-Tests' 'Ring-Definitions-Core-Tests' 'Monticello-Tests' 'MonticelloMocks'
				   'Ring-Definitions-Monticello-Tests' 'Ring-Definitions-Tests-Containers' ) ]
]
