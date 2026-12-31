"
I hold the commands on methods: move them to another class, side, package or protocol, pull them up, push them down, remove them, copy their name, file them out.
The commands that change the selector and its senders are in `SystemCommands-MessageCommands`.

*Depends on*: `Calypso-Commands`, for the superclass of the commands, and `Refactoring-UI`, for the refactorings and their dialogs.

*Used by*: `Calypso-SystemTools-Core` and the plugins of Calypso, which put my commands in their menus or subclass `SycMethodCommand`.
"
Class {
	#name : 'ManifestSystemCommandsMethodCommands',
	#superclass : 'PackageManifest',
	#category : 'SystemCommands-MethodCommands-Manifest',
	#package : 'SystemCommands-MethodCommands',
	#tag : 'Manifest'
}
