"
I let the user run the refactorings: I ask for what they need, such as a new name, warn about what they would break, show the changes, then apply them.

## Entry points

There is one driver for each refactoring, a subclass of `ReInteractionDriver`, such as `ReRenameMethodDriver`. `runRefactoring` runs the whole dialog.
When a refactoring can break code, the driver proposes several choices, which are the subclasses of `ReChoice`: apply it anyway, browse the senders, and so on.

## Interactions with other packages

*Depends on*: `Refactoring-Transformations`, `Spec2-Core` for the dialogs, and `NewTools-Scopes` for the part of the system to work on.

*Used by*: the commands of the tools, in `NewTools-Refactoring-Commands` and in the packages `SystemCommands-*`.

## Extension points

A new refactoring with a dialog needs a subclass of `ReInteractionDriver`. The refactoring itself belongs in `Refactoring-Transformations`.
"
Class {
	#name : 'ManifestRefactoringUI',
	#superclass : 'PackageManifest',
	#category : 'Refactoring-UI-Manifest',
	#package : 'Refactoring-UI',
	#tag : 'Manifest'
}
