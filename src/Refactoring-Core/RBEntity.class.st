"
I am the root of the refactoring model: the objects that stand for the code of the system while a refactoring computes its result. A refactoring does not query or change the real classes; it works on a model, sees its own pending changes in it, and records them as changes (`ReChange`) that are only executed at the end.

My subclasses:
- `RBNamespace`: the model itself, which answers the model entities and records the changes;
- `RBAbstractClass` and its subclasses `RBClass`, `RBMetaclass`, `RBTrait`, `RBTraitedMetaclass`: the classes and traits, instance and class sides;
- `RBMethod`: the methods;
- `RBPackage`: the packages.

I only hold the change factory (`changeFactory`, taken from `ReChangeManager`) and the hooks that name the classes to use for the model entities (`rbClassClass`, `rbMetaclassClass`, `rbTraitClass`, `rbTraitedMetaclassClass`, `rbMethodClass`, `rbPackageClass`) and the parser (`parserClass`).

## Examples

```
RBNamespace exampleChangesOfAddingAMethod
```

## Design Rationale

- A model lets a refactoring check its preconditions and chain several transformations on a state that includes its own previous steps, without touching the system: if it fails or the user cancels the preview, nothing has to be undone.
- The model entities mimic the reflective API of the real ones (`selectors`, `superclass`, `instanceVariableNames`, `sourceCode`...), but only the part refactorings need.
- Entities are created lazily, the first time a refactoring asks for them, and delegate to the real entity (`realClass`, `compiledMethod`, `realPackage`) for everything not changed, so that a model of the whole system stays cheap.
- The `rb…Class` hooks let a subclass of the model use other classes for its entities; today only `RBNamespace>>#defineClass:` uses them, while `RBNamespace>>#createNewClassFor:` names the classes directly.

## Usage

Who creates the model and who uses it:
1. A refactoring or transformation creates its `RBNamespace` lazily (`ReAbstractTransformation>>#model`, on its `defaultEnvironment`), or receives one from a tool, e.g. `SycClassCommand>>#setUpModelFromContext:`, `StRenameClassCommand>>#prepareDriver` or `ReInteractionDriver>>#refactoringScopeOn:`, so that several refactorings share it.
2. The namespace creates the other entities on demand: `classNamed:`, `metaclassNamed:` and `packageNamed:` answer the models of existing classes and packages, `defineClass:` those of new classes; a class creates its `RBMethod`s (`methodFor:`, `compile:classified:`).
3. The refactoring queries and changes the entities. Each change is applied to the model and recorded in the `changes` of the namespace.
4. At the end, the changes are executed by `ReChangeManager` (see `ReChange`), and the model is dropped.

Entities are mutable and belong to one namespace: they are not shared between models nor between processes.
"
Class {
	#name : 'RBEntity',
	#superclass : 'Object',
	#instVars : [
		'changeFactory'
	],
	#category : 'Refactoring-Core-Model',
	#package : 'Refactoring-Core',
	#tag : 'Model'
}

{ #category : 'private - demo' }
RBEntity class >> modelOnWholeSystem [
	"A refactoring model (namespace) on all the classes of the system, for the sample instances of my subclasses."

	^ RBNamespace onEnvironment: RBBrowserEnvironment new
]

{ #category : 'initialization' }
RBEntity >> initialize [
	super initialize.
	changeFactory := ReChangeManager changeFactory
]

{ #category : 'initialization' }
RBEntity >> parserClass [

	^ OCParser
]

{ #category : 'factory access' }
RBEntity >> rbClassClass [
	^ RBClass
]

{ #category : 'factory access' }
RBEntity >> rbMetaclassClass [
	^ RBMetaclass
]

{ #category : 'factory access' }
RBEntity >> rbMethodClass [
	^ RBMethod
]

{ #category : 'factory access' }
RBEntity >> rbPackageClass [

	^ RBPackage
]

{ #category : 'factory access' }
RBEntity >> rbTraitClass [
	^ RBTrait
]

{ #category : 'factory access' }
RBEntity >> rbTraitedMetaclassClass [
	^ RBTraitedMetaclass 
]
