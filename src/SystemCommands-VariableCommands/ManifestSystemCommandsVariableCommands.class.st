"
I hold the commands on instance and class variables: rename, remove, pull up, push down, merge, generate the accessors, or browse and inspect their value.

*Depends on*: `Calypso-Commands`, for the superclass of the commands, and `Refactoring-UI`, for the refactorings and their dialogs.

*Used by*: `Calypso-SystemTools-Core` and `Calypso-SystemTools-FullBrowser`, which put my commands in their menus.

`SycVariableCommand` is the superclass of my commands, and `SycRefactorVariableCommand` the one of the refactorings. Some refactorings exist for both kinds of variables: my extensions give the equivalent for class variables of a refactoring on instance variables.
"
Class {
	#name : 'ManifestSystemCommandsVariableCommands',
	#superclass : 'PackageManifest',
	#category : 'SystemCommands-VariableCommands-Manifest',
	#package : 'SystemCommands-VariableCommands',
	#tag : 'Manifest'
}
