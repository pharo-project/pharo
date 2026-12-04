Class {
	#name : 'BaselineOfHermes',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfHermes',
	#package : 'BaselineOfHermes'
}

{ #category : 'baselines' }
BaselineOfHermes >> baseline: spec [

	<baseline>
	| repository |
	repository := self packageRepositoryURLForSpec: spec.
	spec for: #common do: [
		spec baseline: 'ClapCore' with: [
			spec
				repository: repository;
				className: 'BaselineOfClap';
				loads: #( 'Core' ) ].
		spec baseline: 'ClapTests' with: [
			spec
				repository: repository;
				className: 'BaselineOfClap';
				loads: #( 'Tests' ) ].

		spec
			package: 'Hermes';
			package: 'Hermes-Extensions' with: [ spec requires: #( 'ClapCore' ) ];
			package: 'Hermes-Extensions-Tests' with: [ spec requires: #( 'Hermes-Extensions' 'ClapTests' ) ].
		spec
			group: 'Core' with: { 'Hermes'. 'Hermes-Extensions' };
			group: 'Tests' with: { 'Hermes-Extensions-Tests' } ]
]
