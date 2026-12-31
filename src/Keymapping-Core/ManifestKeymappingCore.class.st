"
I hold the keyboard shortcuts: I link a combination of keys to an action, and find the action to run when keys are pressed.

## Entry points

- `KMKeymap` links a shortcut to an action.
- `KMCategory` groups keymaps, to attach them together to a morph or to the whole system.
- `KMRepository default` holds the categories of the system.
- `KMDispatcher` belongs to a morph. It receives its keyboard events and runs the action that matches.

The combinations themselves are in `Keymapping-KeyCombinations`.

## Interactions with other packages

*Depends on*: `System-Platforms`, because the modifier keys change with the platform.

*Used by*: `Keymapping-Pragmas`, `Tool-Base`, `Morphic-Widgets`, `Spec2-Core`, `Calypso-Commands` and `NewTools-Spotter`.

## Extension points

`KMCategory` is subclassed to declare shortcuts, one in each method with the pragma `<shortcut>`. When the subclass answers `true` to `isGlobalCategory`, its shortcuts work everywhere. `ToolShortcutsCategory`, in `Tool-Base`, is an example.
"
Class {
	#name : 'ManifestKeymappingCore',
	#superclass : 'PackageManifest',
	#category : 'Keymapping-Core-Manifest',
	#package : 'Keymapping-Core',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestKeymappingCore class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Transcript-NonInteractive')
]
