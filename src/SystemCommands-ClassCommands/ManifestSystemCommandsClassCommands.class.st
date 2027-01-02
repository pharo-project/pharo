"
I hold the commands on classes: create, rename, copy, remove and file out a class, or generate methods such as `=` and `hash`.
The browsers decide where the commands are shown: `Calypso-SystemTools-Core` and `Calypso-SystemTools-FullBrowser` declare them in their menus, with the pragma `<calypsoCommands>`.

## Interactions with other packages

*Depends on*: `Calypso-Commands`, for the superclass of the commands, and `Refactoring-UI`, for the refactorings and their dialogs.

*Used by*: the `Calypso-SystemTools-*` packages, `Calypso-Browser` and `NewTools-CodeCritiques`.

## Extension points

`SycSingleClassCommand` is subclassed for a command on one class, and `SycClassCommand` for a command on several.
"
Class {
	#name : 'ManifestSystemCommandsClassCommands',
	#superclass : 'PackageManifest',
	#category : 'SystemCommands-ClassCommands-Manifest',
	#package : 'SystemCommands-ClassCommands',
	#tag : 'Manifest'
}
