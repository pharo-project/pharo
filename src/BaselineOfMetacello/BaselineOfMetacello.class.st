Class {
	#name : 'BaselineOfMetacello',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfMetacello',
	#package : 'BaselineOfMetacello'
}

{ #category : 'baselines' }
BaselineOfMetacello >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec baseline: 'Monticello' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				loads: #( 'Core' 'RemoteRepositories' ) ].

		spec baseline: 'Regex' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				loads: #( 'Core' ) ].

		spec
			package: 'Metacello-Core' with: [ spec requires: #( 'Monticello' 'Regex' ) ];
			package: 'Metacello-CommandLine' with: [ spec requires: #( 'Metacello-Core' ) ];
			package: 'Metacello-MVS' with: [ spec requires: #( 'Metacello-Core' ) ];
			package: 'Metacello-Tests' with: [ spec requires: #( 'Monticello' ) ];
			package: 'Metacello-MVS-Tests' with: [ spec requires: #( 'Metacello-MVS' 'Metacello-Tests' ) ].

		spec
			group: 'Core' with: #( 'Metacello-Core' 'Metacello-CommandLine' 'Metacello-MVS' );
			group: 'Tests' with: #( 'Metacello-Tests' 'Metacello-MVS-Tests' );
			group: 'default' with: #( 'Core' ) ]
]
