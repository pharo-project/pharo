"
I model the actions of a tool as objects, so that menus, toolbars and shortcuts can share them. I know nothing about how a command is shown.

## Entry points

- `CmCommand` is subclassed to define a command: `execute` does the action, and `canBeRun` says whether the present context allows it.
- `CmBlockCommand` makes a command from a block, without a new class.
- `CmCommandGroup` gathers commands and other groups in a tree, which `CmVisitor` walks.

## Interactions with other packages

*Used by*: `Commander2-UI`, which adds what a user interface needs, `Spec2-Commander2`, which builds the menus and toolbars of Spec, `Calypso-Commands`, `DrTests` and the tools of NewTools and Iceberg.

I replace the packages `Commander-*`, the version 1, which are deprecated.

## Extension points

`CmCommandDecorator` and `CmCommandGroupDecorator` are subclassed to add information to commands and groups. `Commander2-UI` works this way.
"
Class {
	#name : 'ManifestCommander2',
	#superclass : 'PackageManifest',
	#category : 'Commander2-Manifest',
	#package : 'Commander2',
	#tag : 'Manifest'
}
