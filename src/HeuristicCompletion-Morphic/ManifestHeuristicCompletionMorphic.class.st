"
I plug the completion of `HeuristicCompletion-Model` in the text editors of Morphic.
`CoCompletionEngine` is a `CompletionEngine`, of `NECompletion-Morphic`: that class handles the keyboard and the menu, and mine gives the entries. When I am loaded, `CoCompletionEngine` becomes the completion engine of `RubSmalltalkEditor`.

`CoStatisticsCompletionEngine` also records which entries the user accepts.
"
Class {
	#name : 'ManifestHeuristicCompletionMorphic',
	#superclass : 'PackageManifest',
	#category : 'HeuristicCompletion-Morphic-Manifest',
	#package : 'HeuristicCompletion-Morphic',
	#tag : 'Manifest'
}
