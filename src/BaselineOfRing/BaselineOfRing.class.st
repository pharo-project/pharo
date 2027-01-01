Class {
	#name : 'BaselineOfRing',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfRing',
	#package : 'BaselineOfRing'
}

{ #category : 'baselines' }
BaselineOfRing >> baseline: spec [
	<baseline>
	spec for: #common
		do: [ 
	
			spec 
				package: 'Ring-Core';
				package: 'Ring-Monticello' with: [ spec requires: #( 'Ring-Core' ) ];
				package: 'Ring-ChunkImporter' with: [ spec requires: #( 'Ring-Core' ) ];
				package: 'Ring-Core-Tests' with: [ spec requires: #( 'Ring-Core' 'Ring-TraitsSupport' 'Ring-RuntimeSupport' ) ];
				package: 'Ring-Monticello-Tests' with: [ spec requires: #( 'Ring-Monticello' 'Ring-Core-Tests' ) ];
				package: 'Ring-ChunkImporter-Tests' with: [ spec requires: #( 'Ring-ChunkImporter' 'Ring-Core-Tests' ) ];
				package: 'Ring-TraitsSupport' with: [ spec requires: #( 'Ring-Core' ) ];
				package: 'Ring-RuntimeSupport' with: [ spec requires: #( 'Ring-Core' ) ].

			spec
				group: 'Core' with: #( 'Ring-Core' 'Ring-Monticello' 'Ring-ChunkImporter' 'Ring-TraitsSupport' 'Ring-RuntimeSupport' );
				group: 'Tests' with: #( 'Ring-Core-Tests' 'Ring-Monticello-Tests' 'Ring-ChunkImporter-Tests' );
				group: 'default' with: #( 'Core' 'Tests' ) ]
]
