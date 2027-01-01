"
I hold the command system of Calypso: how a package declares a command, and how the menus, the toolbars, the shortcuts and the drag and drop of the tools find it.

## Entry points

- `ClyCommand` is the superclass of the commands.
- `ClyCommandMap` receives the declarations. A package adds its commands with a class method that has the pragma `<calypsoCommands>`, often as an extension.
- `ClyToolContext` describes what is selected in a tool when a command runs.

To see all the commands declared in the image:

```smalltalk
ClyCommandRegistry default allEntries
```

The guide `doc/Calypso/Commands.md` of the Pharo repository explains how to declare a command.

## Interactions with other packages

*Depends on*: `Commander2`, on which the commands and the menu groups are built.

*Used by*: `Calypso-Browser`, the plugins of Calypso and the `SystemCommands-*` packages.
"
Class {
	#name : 'ManifestCalypsoCommands',
	#superclass : 'PackageManifest',
	#category : 'Calypso-Commands-Manifest',
	#package : 'Calypso-Commands',
	#tag : 'Manifest'
}
