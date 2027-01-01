"
I hold the system browser of Pharo, with its four panes: packages, classes, protocols and methods.

## Entry points

```smalltalk
ClyFullBrowserMorph openOnMethod: Point >> #x
```

- `ClyFullBrowserMorph` is the browser. It also opens with `openOnClass:` and `openOnPackage:`.
- `ClyFullBrowserContext` is the superclass of the contexts, one for each kind of selection, such as `ClyFullBrowserClassContext`. The commands are declared on them.

I also hold the commands that only make sense in this browser, such as to switch between the instance side and the class side or to show the class hierarchy.

## Interactions with other packages

*Depends on*: `Calypso-SystemTools-Core`, for the editors, `Calypso-Browser`, for the panes, and `Calypso-SystemQueries`, for the code to show.

*Used by*: `Calypso-SystemTools-QueryBrowser` and the plugins that add commands to the system browser.
"
Class {
	#name : 'ManifestCalypsoSystemToolsFullBrowser',
	#superclass : 'PackageManifest',
	#category : 'Calypso-SystemTools-FullBrowser-Manifest',
	#package : 'Calypso-SystemTools-FullBrowser',
	#tag : 'Manifest'
}
