"
I hold the changes that a refactoring makes to the code: add a method, rename a class, remove a variable. Each one is an object that a tool can show before it is executed, and that can be undone.
I check nothing: the conditions of a refactoring are in `Refactoring-Conditions` and `Refactoring-Core`.

## Entry points

- `ReChange` is the root of the changes. `execute` performs a change and answers the change that undoes it.
- `ReCompositeChange` groups changes. This is what a refactoring produces.
- `ReChangeManager` executes the changes and keeps those needed to undo and redo them.
- `ReChangeFactory` creates the changes.

## Interactions with other packages

*Depends on*: `Refactoring-Environment`, and `Shift-ClassBuilder` to change the classes.

*Used by*: `Refactoring-Core`, `Renraku` for the fixes that its critiques propose, `Epicea` and the previews of `NewTools-CodeCritiques`.
"
Class {
	#name : 'ManifestRefactoringChanges',
	#superclass : 'PackageManifest',
	#category : 'Refactoring-Changes-Manifest',
	#package : 'Refactoring-Changes',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestRefactoringChanges class >> ruleUtilityMethodsRuleV1FalsePositive [
	^ #(#(#(#RGClassDefinition #(#ReChangeFactory)) #'2021-10-08T23:52:53.51808+02:00') )
]
