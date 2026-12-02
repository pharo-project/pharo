"
I load the random number generators of Pharo (Random-Core) and their tests.

Core: Random-Core, which also defines UUID.
Tests: Random-Tests.
"
Class {
	#name : 'BaselineOfRandom',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfRandom',
	#package : 'BaselineOfRandom'
}

{ #category : 'baselines' }
BaselineOfRandom >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec baseline: 'CollectionsTests' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				className: 'BaselineOfCollections';
				loads:
					#( 'Collections-Abstract-Tests' 'Collections-Sequenceable-Tests' 'Collections-Unordered-Tests' 'Collections-Support-Tests' ) ].

		spec
			package: 'Random-Core';
			package: 'Random-Tests' with: [ spec requires: #( 'Random-Core' 'CollectionsTests' ) ].

		spec
			group: 'Core' with: #( 'Random-Core' );
			group: 'Tests' with: #( 'Random-Tests' ) ]
]
