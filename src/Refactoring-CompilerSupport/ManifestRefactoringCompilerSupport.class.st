"
I hold two visitors of the syntax tree that the refactorings need: `OCReadBeforeWrittenTester` finds the variables that may be read before they have a value, and `OCReturnNodeAdderVisitor` makes the last statement of a piece of code a return.

## Interactions with other packages

*Depends on*: `AST-Core`.

*Used by*: `Refactoring-Conditions`, `Refactoring-Transformations` and `General-Rules`.
"
Class {
	#name : 'ManifestRefactoringCompilerSupport',
	#superclass : 'PackageManifest',
	#category : 'Refactoring-CompilerSupport-Manifest',
	#package : 'Refactoring-CompilerSupport',
	#tag : 'Manifest'
}
