"
I hold the first system of quality rules of Pharo. I am deprecated: write new rules with `Renraku`.
I stay because other packages still use my classes. `ReSmalllintChecker` of `Renraku` is a subclass of `RBSmalllintChecker`, and `Renraku` also runs my old rules, the subclasses of `RBLintRule`.

## Interactions with other packages

*Depends on*: `Refactoring-Environment`, for the code that a rule checks and for its result.

*Used by*: `Renraku`, `Manifest-Core`, `General-Rules` and `NewTools-RewriterTools-Backend`.
"
Class {
	#name : 'ManifestRefactoringCritics',
	#superclass : 'PackageManifest',
	#category : 'Refactoring-Critics-Manifest',
	#package : 'Refactoring-Critics',
	#tag : 'Manifest'
}

{ #category : 'deprecation' }
ManifestRefactoringCritics class >> isDeprecated [ 

	^ true
]
