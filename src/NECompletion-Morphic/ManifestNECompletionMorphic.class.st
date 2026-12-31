"
I show the completion in a text editor of Morphic: I listen to the keyboard, open the menu of the entries, show the detail of the selected one, and put the accepted one in the text. I also insert the smart characters, such as the closing parenthesis.

## Interactions with other packages

*Depends on*: `NECompletion-Preferences`, for the settings, and `HeuristicCompletion-Model`, for the context that answers the entries.

*Used by*: `HeuristicCompletion-Morphic` and `Spec2-Code-Morphic`.

## Extension points

`CompletionEngine` is subclassed to complete in another way, as `CoCompletionEngine` of `HeuristicCompletion-Morphic` does.
"
Class {
	#name : 'ManifestNECompletionMorphic',
	#superclass : 'PackageManifest',
	#category : 'NECompletion-Morphic-Manifest',
	#package : 'NECompletion-Morphic',
	#tag : 'Manifest'
}
