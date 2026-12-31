"
I build menus from methods scattered in the system: a package adds an item to the menu of another one with a method tagged by a pragma, such as `<worldMenu>`, and no reference to that menu.

## Entry points

`PragmaMenuBuilder` collects the methods that have a given pragma, runs them, and puts their items in a tree. `MenuRegistration` is the item that these methods receive and fill. `MenuRegistrationExample` shows a complete menu.

## Interactions with other packages

*Used by*: `Morphic-Widgets`, which turns my description into a menu, `Keymapping-Pragmas`, `Spec2-Core` and `Spec2-Code-Diff-Morphic`.

I only describe the menu, with `PluggableMenuSpec`. The messages that build the widgets are extensions of `Morphic-Widgets`.
"
Class {
	#name : 'ManifestMenuRegistration',
	#superclass : 'PackageManifest',
	#category : 'MenuRegistration-Manifest',
	#package : 'MenuRegistration',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestMenuRegistration class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'System-Localization')
]
