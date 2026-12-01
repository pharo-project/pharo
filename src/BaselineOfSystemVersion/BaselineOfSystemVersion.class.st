Class {
	#name : 'BaselineOfSystemVersion',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfSystemVersion',
	#package : 'BaselineOfSystemVersion'
}

{ #category : 'baselines' }
BaselineOfSystemVersion >> baseline: spec [

	<baseline>
	| repository |
	repository := self packageRepositoryURLForSpec: spec.
	spec for: #common do: [
		spec baseline: 'Kernel' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				className: 'BaselineOfKernel';
				loads: #( 'Core' 'System-Time' ) ].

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
			baseline: 'SystemSupport' with: [
				spec
					repository: repository;
					loads: #( 'Core' ) ];
			baseline: 'Regex' with: [
				spec
					repository: repository;
					loads: #( 'Core' ) ];
			package: 'System-Version' with: [ spec requires: #( 'Kernel' 'ClapCore' 'SystemSupport' ) ];
			package: 'System-Version-Tests' with: [ spec requires: #( 'ClapTests' 'System-Version' 'Regex' ) ].

		spec
			group: 'Core' with: { 'System-Version' };
			group: 'Tests' with: { 'System-Version-Tests' } ]
]
