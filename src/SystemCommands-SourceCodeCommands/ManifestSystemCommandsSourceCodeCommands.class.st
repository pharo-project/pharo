"
I hold the commands on the code selected in a method: extract a method or a temporary variable, inline, rename a temporary variable, format, inspect the node, run the test.
They apply to a node of the syntax tree, not to a text.

## Interactions with other packages

*Depends on*:
- `Calypso-Commands`, for the superclass of the commands.
- `Refactoring-UI`, for the refactorings and their dialogs.
- `TestRunner-Core`, to run the tests before debugging them.

*Used by*: `Calypso-SystemTools-Core`, which puts my commands in the menu of its method editor, and `Calypso-SystemPlugins-SUnit-Browser`, which uses my trait `TDebugTestsCommandSupport` to run several tests and propose the ones to debug.

## Extension points

`SycSourceCodeCommand` is subclassed for a command on a node, and `SycSourceCodeRefactoringCommand` when it does a refactoring.
"
Class {
	#name : 'ManifestSystemCommandsSourceCodeCommands',
	#superclass : 'PackageManifest',
	#category : 'SystemCommands-SourceCodeCommands-Manifest',
	#package : 'SystemCommands-SourceCodeCommands',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestSystemCommandsSourceCodeCommands class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'SUnit-Core')
]
