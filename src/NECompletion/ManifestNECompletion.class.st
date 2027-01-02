"
I hold the entries that a completion proposes, such as `CoSelectorEntry` for a selector or `CoGlobalEntry` for a class, and the strategies that sort them, the subclasses of `CoCompletionSorter`.
I do not look for the entries and I do not show them: `HeuristicCompletion-Model` finds them, and `NECompletion-Morphic` shows the menu.

*Used by*: `HeuristicCompletion-Model`, `NECompletion-Preferences` and `NewTools-Spotter-Compleshion`.
"
Class {
	#name : 'ManifestNECompletion',
	#superclass : 'PackageManifest',
	#category : 'NECompletion-Manifest',
	#package : 'NECompletion',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestNECompletion class >> manuallyResolvedDependencies [
	^ #(#'Tool-Registry' #'OpalCompiler-Core' #'Tool-Base' #'Text-Core' #'Collections-Abstract')
]
