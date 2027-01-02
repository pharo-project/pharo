"
I hold the interactive side of the compiler: when a user compiles code that has an undeclared variable, I propose to repair it, for example by declaring a variable or by defining a class.

## Entry points

- `OCInteractiveAPI` compiles code for a requestor, usually a code editor, and decides what to do with each problem found.
- `OCCodeReparator` opens the menu of the repairs and applies the chosen one.

## Interactions with other packages

*Depends on*:
- `OpalCompiler-Core` and `AST-Core`, which report the problems as notices. I extend them with the repair to propose.
- `UIManager` and `Morphic-Core`, for the menu and the dialogs.
- `ClassDefinitionPrinters`, for the definition proposed when a class or trait is missing.

*Used by*: the code editors, through the `compile:` methods with a `notifying:` argument that I add to `Behavior`.

## Design Rationale

I am apart from `OpalCompiler-Core` so that the compiler loads and runs in an image without user interface.
"
Class {
	#name : 'ManifestOpalCompilerUI',
	#superclass : 'PackageManifest',
	#category : 'OpalCompiler-UI-Manifest',
	#package : 'OpalCompiler-UI',
	#tag : 'Manifest'
}
