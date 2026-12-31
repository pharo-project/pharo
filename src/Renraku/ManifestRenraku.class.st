"
I check the quality of code with rules, and report what breaks them.

- An entity is what is checked: a method, a class, a package or a node of the syntax tree.
- A rule, a subclass of `ReAbstractRule`, says what is wrong in an entity and why.
- A critique, a subclass of `ReAbstractCritique`, links an entity to the rule that it breaks, points to the faulty code, and can propose a fix.

I hold the framework and few rules. The others are in `General-Rules`, `SUnit-Rules` and `Specific-Rules`.

## Entry points

```smalltalk
(Object >> #printString) critiques
```

- `ReCriticEngine` computes the critiques of one entity, and `ReSmalllintChecker` those of a set of packages or classes.
- `ReRuleManager` knows the rules to run. Send `reset` to its class when a new rule is not seen.
- `ReSystemAnnouncer` announces what happens to the critiques.

## Interactions with other packages

*Depends on*: `Manifest-Core`, to keep in the manifest of a package the critiques that its authors rejected, `AST-Core`, `Refactoring-Changes` and `Refactoring-Transformations` for the fixes, and `Refactoring-Critics`, my deprecated ancestor.

*Used by*: the packages of rules, `Renraku-CLI`, `NewTools-CodeCritiques` and `Calypso-SystemPlugins-Critic-Browser`.

The actions of the user on a critique, which need dialogs, are in `Renraku-UI`.

## Extension points

Subclass `ReAbstractRule` to add a rule, or `ReNodeMatchRule` and `ReNodeRewriteRule` when a code pattern can describe the fault. Nothing else has to be registered. The guide is `doc/QualityRules/QualityRules.md`, in the repository of Pharo.
"
Class {
	#name : 'ManifestRenraku',
	#superclass : 'PackageManifest',
	#category : 'Renraku-Manifest',
	#package : 'Renraku',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestRenraku class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'System-Localization')
]

{ #category : 'code-critics' }
ManifestRenraku class >> ruleBadMessageRule2V1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGMethodDefinition #(#'ReAbstractRule class' #isVisible #true)) #'2023-09-22T10:50:00.890614+02:00') )
]

{ #category : 'code-critics' }
ManifestRenraku class >> ruleCollectionProtocolRuleV1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGMethodDefinition #(#ReSmalllintChecker #reParseRule #false)) #'2026-06-26T11:55:40.660161+02:00') )
]
