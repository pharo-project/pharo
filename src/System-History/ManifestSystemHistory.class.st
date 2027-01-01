"
I hold a history of actions, to undo and redo them.

## Entry points

- `HistoryIterator` records pairs of undo and redo messages, and goes through them with `undo` and `redo`. Records can be grouped, to undo several of them at once.
- `ConfigurableHistoryIterator` takes two blocks, one for each direction, and applies them to the recorded objects.

## Interactions with other packages

*Used by*: `Morphic-Widgets`, `Spec2-Adapters-Morphic` and `NewTools-FileBrowser`.

I know nothing of the changes of the code: these are in `Epicea`.
"
Class {
	#name : 'ManifestSystemHistory',
	#superclass : 'PackageManifest',
	#category : 'System-History-Manifest',
	#package : 'System-History',
	#tag : 'Manifest'
}
