"
I hold the base of the refactoring engine: the model of the code on which a refactoring works, and the superclasses of the refactorings and of their conditions.
The refactorings themselves are in `Refactoring-Transformations`.

## Entry points

- `RBNamespace` is a model of the system. A refactoring changes the model, sees its own changes in it, and touches the real code only at the end. `RBClass`, `RBMethod` and `RBPackage` are the elements of the model.
- `ReAbstractTransformation` is the root of all the operations. `generateChanges` answers their changes, and `execute` applies them.
- `ReRefactoring` is the root of those that check that the behavior of the program is kept.

## Interactions with other packages

*Depends on*: `Refactoring-Environment` for the part of the system to work on, `Refactoring-Changes` for the result, `AST-Core` and `ParseTreeRewriter`.

*Used by*: `Refactoring-Conditions`, `Refactoring-Transformations`, `Refactoring-UI` and the commands of the tools, such as `NewTools-Refactoring-Commands`.

What to ask and to show to the user is in `Refactoring-UI`.
"
Class {
	#name : 'ManifestRefactoringCore',
	#superclass : 'PackageManifest',
	#category : 'Refactoring-Core-Manifest',
	#package : 'Refactoring-Core',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestRefactoringCore class >> ruleNoUnusedInstanceVariableRuleV1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGClassDefinition #(#ReIsTemporaryVariableCondition)) #'2024-09-24T05:27:08.432121+02:00') )
]

{ #category : 'code-critics' }
ManifestRefactoringCore class >> ruleVariableReferencedOnceRuleV1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGClassDefinition #(#ReIsTemporaryVariableCondition)) #'2024-09-24T05:26:59.705114+02:00') )
]
