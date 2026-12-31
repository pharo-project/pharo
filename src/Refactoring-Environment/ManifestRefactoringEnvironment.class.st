"
I select a part of the system, such as some packages, a class hierarchy or the senders of a message, so that a tool searches, browses or refactors only this part.

## Entry points

`RBBrowserEnvironment` is the whole system. Ask it for a smaller environment, or for the result of a search, which is an environment too:

```smalltalk
(RBBrowserEnvironment new forPackageNames: #( 'Kernel' )) referencesTo: #asArray
```

- `RBPackageEnvironment`, `RBClassEnvironment` and `RBSelectorEnvironment` hold packages, classes and methods.
- Environments combine with `&`, `|` and `not`.
- `asEnvironment`, sent to a class or a package, answers its environment.

## Interactions with other packages

*Depends on*: almost nothing but the packages of the bootstrap. I am the lowest package of the refactoring engine.

*Used by*: `Refactoring-Core`, `Refactoring-Changes`, `Refactoring-Critics`, `Calypso-SystemQueries`, `NewTools-Scopes` and `NewTools-MethodBrowsers`.
"
Class {
	#name : 'ManifestRefactoringEnvironment',
	#superclass : 'PackageManifest',
	#category : 'Refactoring-Environment-Manifest',
	#package : 'Refactoring-Environment',
	#tag : 'Manifest'
}
