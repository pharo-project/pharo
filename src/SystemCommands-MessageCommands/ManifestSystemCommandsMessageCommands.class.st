"
I hold the commands on a message, that is, on a selector and all its implementors and senders: rename it, add or remove an argument, replace its senders, deprecate it.
The commands on one method are in `SystemCommands-MethodCommands`.

*Depends on*: `Calypso-Commands`, for the superclass of the commands, and `Refactoring-UI`, for the refactorings and their dialogs.

*Used by*: `Calypso-SystemTools-Core` and `Calypso-SystemTools-QueryBrowser`, which put my commands in their menus.

`SycMessageCommand` is the superclass of my commands. A `SycMessageDescription` gives them the selector and its arguments.
"
Class {
	#name : 'ManifestSystemCommandsMessageCommands',
	#superclass : 'PackageManifest',
	#category : 'SystemCommands-MessageCommands-Manifest',
	#package : 'SystemCommands-MessageCommands',
	#tag : 'Manifest'
}
