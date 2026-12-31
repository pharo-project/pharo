"
I hold the operations that change code: rename a method, extract a method, pull up a variable, and all those that the menus of the tools propose.

There are two kinds of operations:
- A refactoring, a subclass of `ReRefactoring`, checks that the behavior of the program is kept.
- A transformation, a subclass of `ReTransformation`, changes the code without this check. Refactorings are built from transformations.

The name of a class does not always tell its kind: some classes named `…Transformation` are refactorings.

## Interactions with other packages

*Depends on*: `Refactoring-Core` for the model and the superclasses, `Refactoring-Conditions` for the checks, `Refactoring-CompilerSupport`, `AST-Core` and `ParseTreeRewriter`.

*Used by*: `Refactoring-UI`, the packages `SystemCommands-*`, `Renraku` and `General-Rules` for the fixes of some critiques, and `Epicea` to replay the refactorings of its logs.

I ask nothing to the user: this is the job of `Refactoring-UI`.
"
Class {
	#name : 'ManifestRefactoringTransformations',
	#superclass : 'PackageManifest',
	#category : 'Refactoring-Transformations-Manifest',
	#package : 'Refactoring-Transformations',
	#tag : 'Manifest'
}
