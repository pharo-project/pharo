"
I hold the tools that the browsers of Calypso open to edit code: the editors of methods, class definitions and new classes, with the icons of the packages, classes and methods in the lists.

## Entry points

- `ClyMethodCodeEditorToolMorph` edits a method, and `ClyMethodCreationToolMorph` a new one.
- `ClyClassDefinitionEditorToolMorph` edits a class definition, and `ClyClassCreationToolMorph` a new one.
- `ClySystemBrowserContext` is the superclass of the contexts of the browsers on code.

## Interactions with other packages

*Depends on*:
- `Calypso-Browser`, for the superclasses of the tools, and `Calypso-SystemQueries`, for the code they show.
- The `SystemCommands-*` packages, for the commands on code. I declare where they appear in the browsers.
- `ClassParser` and `ClassDefinitionPrinters`, to read and print the class definitions.

*Used by*: `Calypso-SystemTools-FullBrowser`, `Calypso-SystemTools-QueryBrowser` and the plugins of Calypso.
"
Class {
	#name : 'ManifestCalypsoSystemToolsCore',
	#superclass : 'PackageManifest',
	#category : 'Calypso-SystemTools-Core-Manifest',
	#package : 'Calypso-SystemTools-Core',
	#tag : 'Manifest'
}
