"
I am the root of the refactoring changes: objects that describe one modification of the code (add a method, remove a class, rename an instance variable, add a package...) and perform it when they are executed. A refactoring does not modify the system while it computes: it records changes, which can be previewed, filtered, executed, and undone.

My subclasses are elementary changes (`ReClassChange` and its subclasses for classes, methods, variables, protocols and comments; `RePackageChange` for packages) and `ReCompositeChange`, which groups changes. They are not refactorings: they do not check preconditions and do not preserve behavior. Refactorings do that and use me to apply the result.

The key messages are `execute`, which performs the change and answers the change that undoes it, and `changes`/`changesSize`, which see a single change and a composite one the same way.

## Examples

```
ReChange instanceAddMethod
```

## Design Rationale

- Changes are a Command pattern: describing the modification apart from performing it lets tools preview it (`textToDisplay`, `oldVersionTextToDisplay`, `changesToDisplayIn:`), let the user deselect some changes, and execute them later.
- `execute` answers the inverse change (`asUndoOperation` in the subclasses), so undo and redo are only more executions; `ReChangeManager` keeps them in its undo and redo lists.
- I follow the Composite pattern: an elementary change answers itself as its only change (`changes`, `changesSize` is 1), so clients can walk a tree of changes without testing what they hold.
- Elementary changes refer to classes by name and look them up in `onSystemEnvironment` when executed: the class may not exist yet (it is added by an earlier change) or may have been renamed (`renameChangesForClass:to:` rewrites pending changes during a class rename).

## Usage

Who creates changes and who uses them:
1. Refactorings and transformations work on an `RBNamespace`, the model of the system they change. Its `changes` is a `ReCompositeChange` created by `ReChangeFactory>>#compositeRefactoryChange`, and each modification of the model adds an elementary change to it through the `ReCompositeChange` API (`compile:in:`, `addInstanceVariable:to:`, `renameClass:to:`...), which asks the `ReChangeFactory` for the change.
2. Tools show the changes and let the user pick them: the preview presenters (`StRefactoringPreviewPresenter`, `SycRefactoringPreviewPresenter`, `StChangesBrowserPresenter`...).
3. The changes are executed through the change manager: `ReAbstractTransformation>>#performChanges:` and the presenters call `ReChangeManager>>#performCompositeChange:` or `performChanges:`, which executes them and stores the answered undo changes.

A change is mutable while it is built, then executed once by the change manager. Its undo change is a new change, executed when the user undoes the refactoring.

## Invariants and Assumptions

- A change takes its environment and its factory when created (`onSystemEnvironment` defaults to `Smalltalk globals`, `changeFactory` to the factory of `ReChangeManager`).
- Executing a change assumes that the state it describes still holds (e.g. the class exists): changes are meant to be executed soon after they are computed, in order.
"
Class {
	#name : 'ReChange',
	#superclass : 'Object',
	#instVars : [
		'name',
		'changeFactory',
		'onSystemEnvironment'
	],
	#category : 'Refactoring-Changes',
	#package : 'Refactoring-Changes'
}

{ #category : 'instances' }
ReChange class >> instanceAddMethod [
	"A change that would compile a method in Object. It is only described: nothing happens until it is executed."

	<sampleInstance>
	^ ReAddMethodChange compile: 'answerFortyTwo ^ 42' in: Object
]

{ #category : 'accessing' }
ReChange >> changeForClass: aClassName selector: aSelector [

	^ nil
]

{ #category : 'accessing' }
ReChange >> changeForMetaclass: aClassName selector: aSelector [

	^ nil
]

{ #category : 'accessing' }
ReChange >> changeStamp [

	^ Date today mmddyyyy , ' '
	  , ((String streamContents: [ :s | Time now print24: true on: s ])
			   copyFrom: 1
			   to: 5)
]

{ #category : 'printing' }
ReChange >> changeString [
	^self class name
]

{ #category : 'accessing' }
ReChange >> changes [

	^ Array with: self
]

{ #category : 'accessing' }
ReChange >> changesSize [

	^ 1
]

{ #category : 'printing' }
ReChange >> changesToDisplayIn: aChangeBrowser [

	^ { self }
]

{ #category : 'accessing' }
ReChange >> dependentChanges [

    ^ #()
]

{ #category : 'displaying' }
ReChange >> displayString [

	^ name ifNil: [ self changeString ] ifNotNil: [ name ]
]

{ #category : 'performing-changes' }
ReChange >> execute [
	^self executeNotifying: []
]

{ #category : 'private' }
ReChange >> executeNotifying: aBlock [
	self subclassResponsibility
]

{ #category : 'initialization' }
ReChange >> initialize [
	super initialize.
	onSystemEnvironment := Smalltalk globals.
	changeFactory := ReChangeManager changeFactory
]

{ #category : 'testing' }
ReChange >> isInScope: anEnvironment [

	^ self subclassResponsibility
]

{ #category : 'accessing' }
ReChange >> name [

	^ name ifNil: [ self changeString ] ifNotNil: [ name ]
]

{ #category : 'initialization' }
ReChange >> name: aString [
	
	name := aString
]

{ #category : 'accessing' }
ReChange >> nameToDisplay [

	^ self name
]

{ #category : 'accessing' }
ReChange >> oldVersionTextToDisplay [

	^ ''
]

{ #category : 'accessing' }
ReChange >> onSystemEnvironment [

	^ onSystemEnvironment
]

{ #category : 'accessing' }
ReChange >> onSystemEnvironment: anObject [

	onSystemEnvironment := anObject
]

{ #category : 'accessing' }
ReChange >> renameChangesForClass: oldClassName to: newClassName [
	"We're in the middle of performing a rename operation. If we stored the class name, we need to change the class name to the new name to perform the compiles."

	self subclassResponsibility
]

{ #category : 'accessing' }
ReChange >> textToDisplay [

	^ self name
]
