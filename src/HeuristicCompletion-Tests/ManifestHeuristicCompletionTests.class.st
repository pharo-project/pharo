"
I hold the tests of `HeuristicCompletion-Model` and `HeuristicCompletion-Morphic`.
Some of them complete code of the packages `HeuristicCompletion-Analyser-Data*`, and compare the names and selectors found there: a class or method added to these packages can break them.
`CoCompletionEngineTest` runs again the tests of `CompletionEngineTest`, of `NECompletion-Tests`, with my engine.
"
Class {
	#name : 'ManifestHeuristicCompletionTests',
	#superclass : 'PackageManifest',
	#category : 'HeuristicCompletion-Tests-Manifest',
	#package : 'HeuristicCompletion-Tests',
	#tag : 'Manifest'
}
