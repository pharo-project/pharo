Class {
	#name : 'BaselineOfHeuristicCompletion',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfHeuristicCompletion',
	#package : 'BaselineOfHeuristicCompletion'
}

{ #category : 'baselines' }
BaselineOfHeuristicCompletion >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec
			baseline: 'MorphicWidgets';
			baseline: 'Shout' with: [ spec loads: #( 'Core' ) ];
			baseline: 'ShoutTests' with: [
				spec
					className: 'BaselineOfShout';
					loads: #( 'Tests' ) ];
			baseline: 'Traits' with: [ spec loads: #( 'core-traits' ) ];
			"The entries are browsed with the tools of the system"
			baseline: 'UIInfrastructure'.

		spec
			package: 'NECompletion' with: [ spec requires: #( 'Shout' 'Traits' 'UIInfrastructure' ) ];
			package: 'NECompletion-Preferences' with: [ spec requires: #( 'NECompletion' ) ];
			package: 'HeuristicCompletion-Model' with: [ spec requires: #( 'NECompletion' 'NECompletion-Preferences' ) ];
			package: 'NECompletion-Morphic' with: [ spec requires: #( 'HeuristicCompletion-Model' 'MorphicWidgets' ) ];
			package: 'HeuristicCompletion-Morphic' with: [ spec requires: #( 'HeuristicCompletion-Model' 'NECompletion-Morphic' ) ];
			"Uses the dependency analyser of NewTools, so it is not in the group Core"
			package: 'HeuristicCompletion-Dependencies' with: [ spec requires: #( 'HeuristicCompletion-Model' ) ].

		spec
			package: 'HeuristicCompletion-Analyser-Data';
			package: 'HeuristicCompletion-Analyser-Data2';
			package: 'HeuristicCompletion-Analyser-Data3' with: [ spec requires: #( 'HeuristicCompletion-Analyser-Data2' ) ];
			package: 'HeuristicCompletion-Analyser-Data4'
			with: [ spec requires: #( 'HeuristicCompletion-Analyser-Data' 'HeuristicCompletion-Analyser-Data2' ) ];
			package: 'NECompletion-Tests' with: [ spec requires: #( 'HeuristicCompletion-Morphic' ) ];
			package: 'HeuristicCompletion-Tests' with: [ spec requires: #( 'HeuristicCompletion-Morphic' 'NECompletion-Tests' 'ShoutTests' ) ];
			package: 'HeuristicCompletion-Dependencies-Tests'
			with: [ spec requires: #( 'HeuristicCompletion-Dependencies' 'HeuristicCompletion-Tests' 'HeuristicCompletion-Analyser-Data3' 'HeuristicCompletion-Analyser-Data4' ) ];
			package: 'HeuristicCompletion-Benchmarks' with: [ spec requires: #( 'HeuristicCompletion-Model' ) ];
			package: 'HeuristicCompletion-Benchmarks-Tests' with: [ spec requires: #( 'HeuristicCompletion-Benchmarks' ) ].

		spec
			group: 'Core'
			with: #( 'NECompletion' 'NECompletion-Preferences' 'NECompletion-Morphic' 'HeuristicCompletion-Model' 'HeuristicCompletion-Morphic' );
			group: 'Tests' with: #( 'Core' 'NECompletion-Tests' 'HeuristicCompletion-Tests' );
			group: 'default'
			with: #( 'Tests' 'HeuristicCompletion-Dependencies' 'HeuristicCompletion-Dependencies-Tests'
				   'HeuristicCompletion-Benchmarks' 'HeuristicCompletion-Benchmarks-Tests' ) ]
]
