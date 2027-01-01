"
I hold the way for the code of the system to ask something to the user, such as a confirmation, a text or a choice, without knowing which user interface runs.

## Entry points

`UIManager default` is the manager in use:
- `MorphicUIManager`, in `Morphic-Core`, opens dialogs.
- `NonInteractiveUIManager` is used without user interface. It signals an error when code needs an answer.
- `DummyUIManager` runs an image without user interface, and redefines the requests that need the user.

`UIManager class>>#nonInteractiveDuring:` runs a block without any request to the user.

## Interactions with other packages

*Used by*: `Morphic-Core`, `OSWindow-Core`, `OSWindow-SDL2`, `Tool-Base`, `OpalCompiler-UI` and `Spec2-Adapters-Morphic`.

*Must not depend on*: Morphic or the debuggers. Both use me, and Morphic must load without the debuggers.

## Extension points

`UIManager` is subclassed for each kind of user interface.
"
Class {
	#name : 'ManifestUIManager',
	#superclass : 'PackageManifest',
	#category : 'UIManager-Manifest',
	#package : 'UIManager',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestUIManager class >> manuallyResolvedDependencies [
	^ #(#'Collections-Streams')
]
