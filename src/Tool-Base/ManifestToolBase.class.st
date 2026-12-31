"
I hold what the tools of the image share and that has no user interface of its own: the messages that open a browser on senders, implementors or references, the shortcuts, and the choice of the protocol of a new method.

## Entry points

- `SystemNavigation` receives from me the messages that begin with `browse`, such as `browseAllSendersOf:`.
- `PharoShortcuts` keeps the shortcuts common to the tools, so that they are defined only once.
- `MethodClassifier` proposes a protocol for a method.
- `NavigationHistory` keeps the previous and next pages of a browser.

```smalltalk
SystemNavigation default browseAllSendersOf: #printOn:
```

## Interactions with other packages

*Used by*: `Morphic-Widgets`, `Calypso-SystemTools-Core`, `NewTools-Debugger-Commands`, `NewTools-MethodBrowsers` and `NewTools-Spotter`.

The browsers to open come from `Tool-Registry`: I name none of them.
"
Class {
	#name : 'ManifestToolBase',
	#superclass : 'PackageManifest',
	#category : 'Tool-Base-Manifest',
	#package : 'Tool-Base',
	#tag : 'Manifest'
}
