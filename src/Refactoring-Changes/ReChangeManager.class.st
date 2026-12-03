"
I am the change manager of the refactorings: I execute the changes that refactorings produce and keep what is needed to undo and redo them. There is one instance for the image (`ReChangeManager instance`); `new` is forbidden.

The key messages are `performCompositeChange:` and `performChanges:` to execute changes, `undoLastRefactoring` (also in the world menu, under Refactoring) to undo, and `changeFactory`, the `ReChangeFactory` that every change and model uses to create changes.

## Examples

```
ReChangeManager instanceUnique
```

## Design Rationale

- Executing a change answers its undo change (see `ReChange`); I push it on my `undo` stack, so undo is executing what I kept. `undoPointers` records, for each refactoring, how many changes to undo so that `undoLastRefactoring` undoes a whole refactoring.
- The undo list is bounded (`UndoSize`, 20 by default, configurable in the settings) and the oldest changes are dropped.
- I listen to the code change announcements (`connectToChanges`): when the code changes by other means than a refactoring, the undo and redo lists no longer match the code, so I clear them (`update:`). While I execute changes, `ignoreChangesWhile:` keeps my own changes from clearing them.
- I hold the change factory so that it can be replaced in one place (the idea is a factory whose changes use the atomic class installer).

## Usage

1. The class creates the unique instance lazily (`instance`), which subscribes to the code changes; `nuke` (called when the class is initialized or unloaded) releases it and unsubscribes it.
2. Refactorings and tools send me their changes: `ReAbstractTransformation>>#performChanges:` sends `performCompositeChange:`, and the preview presenters (`StRefactoringPreviewPresenter`, `SycRefactoringPreviewPresenter`, `StChangesBrowserPresenter`, `StRewriteCritiqueChangesBrowserPresenter`...) and `MCPRewriteMethodsCommand` send `performChanges:` with the changes the user kept.
3. Every change and model asks me for the factory: `ReChange>>#initialize`, `RBEntity>>#initialize`, `ReChangeFactory class>>#instance`.
4. The user undoes the last refactoring from the world menu (`undoLastRefactoring`).

My state is global to the image and is not meant to be used from several processes at the same time.
"
Class {
	#name : 'ReChangeManager',
	#superclass : 'Object',
	#instVars : [
		'undo',
		'redo',
		'undoPointers',
		'isPerformingRefactoring',
		'changeFactory'
	],
	#classVars : [
		'Counter',
		'Instance',
		'UndoSize'
	],
	#category : 'Refactoring-Changes',
	#package : 'Refactoring-Changes'
}

{ #category : 'change - factory' }
ReChangeManager class >> changeFactory [

	^ self instance changeFactory
]

{ #category : 'class initialization' }
ReChangeManager class >> counter [

	^ Counter ifNil: [ Counter := 0 ]
]

{ #category : 'class initialization' }
ReChangeManager class >> initialize [
	"Renamed in Pharo 14"
	self deprecatedAliases: { #RBRefactoryChangeManager }.
	
	self nuke.
	UndoSize := 20
]

{ #category : 'instance creation' }
ReChangeManager class >> instance [

	^ Instance ifNil: [ Instance := self basicNew initialize ]
]

{ #category : 'instances' }
ReChangeManager class >> instanceUnique [
	"The change manager shared by the whole image, which keeps the undo and redo lists of the refactorings."

	<sampleInstance>
	^ self instance
]

{ #category : 'world menu' }
ReChangeManager class >> menuCommandOn: aBuilder [
	<worldMenu>
	(aBuilder item: #'Undo last refactoring')
				action: [self instance undoLastRefactoring];
				parent: #Refactoring;
				help: 'Undo last refactoring';
				order: 10;
				iconName: #smallUndo
]

{ #category : 'instance creation' }
ReChangeManager class >> new [

	^ self shouldNotImplement
]

{ #category : 'actions' }
ReChangeManager class >> nextCounter [

	Counter := self counter + 1.
	^ self counter
]

{ #category : 'public' }
ReChangeManager class >> nuke [

	Instance ifNil: [ ^ self ].

	Instance release.
	Instance := nil
]

{ #category : 'actions' }
ReChangeManager class >> resetCounter [

	Counter := nil
]

{ #category : 'class initialization' }
ReChangeManager class >> undoSize [

	^ UndoSize
]

{ #category : 'class initialization' }
ReChangeManager class >> undoSize: anInteger [

	UndoSize := anInteger max: 0
]

{ #category : 'public' }
ReChangeManager class >> unload [

	self nuke
]

{ #category : 'public access' }
ReChangeManager >> addUndo: aRefactoringChange [
	
	undo push: aRefactoringChange.
	undo size > UndoSize
		ifTrue: [ 
			"Remove the element at the bottom of the stack"
			undo removeLast 
		].
	redo := OrderedCollection new
]

{ #category : 'public access' }
ReChangeManager >> addUndoPointer: aNumber [
	undoPointers push: aNumber
]

{ #category : 'change - factory' }
ReChangeManager >> changeFactory [

	^ changeFactory
]

{ #category : 'private' }
ReChangeManager >> clearUndoRedoList [
	undo := Stack new.
	redo := OrderedCollection new.
	undoPointers := Stack new.
	self class resetCounter
]

{ #category : 'initialization' }
ReChangeManager >> connectToChanges [

	self class codeChangeAnnouncer weak
		when: PackageTagAnnouncement,
				ClassAdded,
				ClassModifiedClassDefinition,
				ClassRemoved,
				ClassRenamed,
				MethodAdded,
				MethodModified,
				MethodRemoved, 
				ProtocolAnnouncement
		send: #update:
		to: self
]

{ #category : 'initialization' }
ReChangeManager >> disconnectFromChanges [

	self class codeChangeAnnouncer unsubscribe: self
]

{ #category : 'testing' }
ReChangeManager >> hasRedoableOperations [
	^ redo isNotEmpty
]

{ #category : 'testing' }
ReChangeManager >> hasUndoableOperations [
	^ undo isNotEmpty
]

{ #category : 'public access' }
ReChangeManager >> ignoreChangesWhile: aBlock [
	isPerformingRefactoring
		ifTrue: [ ^ aBlock value ].
	isPerformingRefactoring := true.
	aBlock ensure: [ isPerformingRefactoring := false ]
]

{ #category : 'initialization' }
ReChangeManager >> initialize [

	super initialize.
	changeFactory := ReChangeFactory new.
	self clearUndoRedoList.
	isPerformingRefactoring := false.
	self connectToChanges
]

{ #category : 'public access' }
ReChangeManager >> lastUndoPointer [
	^ undoPointers pop
]

{ #category : 'public access' }
ReChangeManager >> performChanges: aRefactoringChangesList [

	| compositeChange |
	aRefactoringChangesList ifEmpty: [ ^ self ].
	compositeChange := ReCompositeChange new.
	compositeChange onSystemEnvironment:
		aRefactoringChangesList first onSystemEnvironment.
	compositeChange changes: aRefactoringChangesList.
	self performCompositeChange: compositeChange
]

{ #category : 'public access' }
ReChangeManager >> performCompositeChange: aCompositeChange [

	self ignoreChangesWhile: [
		self addUndo: aCompositeChange execute.
		self addUndoPointer: self class nextCounter ]
]

{ #category : 'public access' }
ReChangeManager >> redoChange [
	^ redo last
]

{ #category : 'public access' }
ReChangeManager >> redoOperation [
	redo ifEmpty: [ ^ self ].
	self ignoreChangesWhile: [
		| change |
		change := redo removeLast.
		undo add: change execute ]
]

{ #category : 'initialization' }
ReChangeManager >> release [

	self disconnectFromChanges
]

{ #category : 'public access' }
ReChangeManager >> undoChange [

	^ undo pop
]

{ #category : 'menu' }
ReChangeManager >> undoLastRefactoring [

	self undoPointers ifNotEmpty: [
	[ |limit list|
		list := OrderedCollection new.
		limit := self lastUndoPointer .
		1 to: limit do:[ :i | list add: self undoChange ].
		list do: [ :e | e execute ].
		^ list
	 ] asJob
		title: 'Refactoring';
		run]
	ifEmpty: [ InformativeNotification signal:  'There aren''t refactorings to undo.'  ]
]

{ #category : 'public access' }
ReChangeManager >> undoOperation [

	undo ifEmpty: [ ^ self ].
	self ignoreChangesWhile: [
		| change |
		"Retrieve the element at the top"
		change := self undoChange.
		redo add: change execute ]
]

{ #category : 'public access' }
ReChangeManager >> undoPointers [

	^ undoPointers
]

{ #category : 'updating' }
ReChangeManager >> update: anEvent [

	isPerformingRefactoring ifFalse: [ self clearUndoRedoList ]
]
