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
		spec baseline: 'MorphicWidgets'.
		spec baseline: 'Shout' with: [ spec loads: #( 'Core' ) ].
		spec baseline: 'Traits' with: [ spec loads: #( 'core-traits' ) ].
		spec package: 'NECompletion' with: [ 
			spec requires: #( 'Traits' 'Shout' ) ].
		spec package: 'NECompletion-Preferences' with: [ 
			spec requires: #( 'NECompletion' 'MorphicWidgets' ) ].
		"It also uses StDependencyChecker, of NewTools"
		spec package: 'HeuristicCompletion-Model' with: [ 
			spec requires: #( 'NECompletion' 'NECompletion-Preferences' ) ].
		"CompletionEngine uses CoCompletionContext, of HeuristicCompletion-Model"
		spec package: 'NECompletion-Morphic' with: [ 
			spec requires: #( 'HeuristicCompletion-Model' 'MorphicWidgets' ) ].
		spec package: 'NECompletion-Tests' with: [ 
			spec requires: #( 'HeuristicCompletion-Morphic' ) ].
		spec package: 'HeuristicCompletion-Analyser-Data'.
		spec package: 'HeuristicCompletion-Analyser-Data2'.
		spec package: 'HeuristicCompletion-Analyser-Data3'.
		spec package: 'HeuristicCompletion-Analyser-Data4'.
		spec package: 'HeuristicCompletion-Morphic' with: [ 
			spec requires: #( 'HeuristicCompletion-Model' 'NECompletion-Morphic' ) ].
		spec package: 'HeuristicCompletion-Tests' with: [ 
			spec requires: #( 'NECompletion-Tests' 
			'HeuristicCompletion-Model' 
			'HeuristicCompletion-Analyser-Data' 
			'HeuristicCompletion-Analyser-Data2' 
			'HeuristicCompletion-Analyser-Data3'  
			'HeuristicCompletion-Analyser-Data4' ) ].
		spec package: 'HeuristicCompletion-Benchmarks' with:[
			spec requires: 'HeuristicCompletion-Model']
		].
		spec package: 'HeuristicCompletion-Benchmarks-Tests' with: [ 
			spec requires: 'HeuristicCompletion-Benchmarks' 
		].
	

]
