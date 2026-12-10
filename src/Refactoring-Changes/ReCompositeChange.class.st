"
I am a composition of refactoring changes: I hold an ordered list of changes (`changes`), which may be elementary changes or other composites, and I execute them in order.

I am also the API refactorings use to record their changes: my `refactory - changes` methods (`compile:in:`, `compile:in:classified:`, `defineClass:`, `removeClass:`, `addInstanceVariable:to:`, `renameClass:to:`, `renameInstanceVariable:to:in:`, `comment:in:`, `addPackageNamed:`...) ask the change factory for the right change and add it to my list.

`ReRenameClassChange` and `ReRenameVariableChange` are composites because a rename must run the changes that rewrite the references together with the rename itself (e.g. a variable rename adds the new variable, copies the values, runs the contained changes, then removes the old variable).

## Examples

```
ReCompositeChange instanceAddingAVariableAndAMethod
```

## Design Rationale

- I implement the operations of an environment (add, remove, rename...) by recording them, so that a refactoring changes a model (`RBNamespace`) and gets the list of changes to apply for free.
- Executing me executes my changes in order and answers a copy of me holding their undo changes in reverse order, so that undoing me undoes the last change first.
- `changeForClass:selector:` and `changeForMetaclass:selector:` search my changes from the last one, so that the latest change of a method wins.
- `addProtocolNamed:in:`, `removeProtocolNamed:in:` and `selector:in:classified:` create their changes directly instead of going through the change factory (flagged `#todo`).

## Usage

1. `ReChangeFactory>>#compositeRefactoryChange` and `compositeRefactoryChangeNamed:` create me; `RBNamespace>>#initialize` keeps one as the `changes` of the model a refactoring works on; `ReChangeManager>>#performChanges:` wraps a list of changes in one.
2. The refactoring adds changes to me through my `refactory - changes` API while it transforms the model; tools may remove some (`removeChange:`) after a preview.
3. `ReChangeManager>>#performCompositeChange:` executes me and keeps my undo.

See `ReChange` for the life cycle of changes.
"
Class {
	#name : 'ReCompositeChange',
	#superclass : 'ReChange',
	#instVars : [
		'changes',
		'newName',
		'oldName'
	],
	#category : 'Refactoring-Changes',
	#package : 'Refactoring-Changes'
}

{ #category : 'instances' }
ReCompositeChange class >> instanceAddingAVariableAndAMethod [
	"A composite change, as a refactoring builds it, that would add an instance variable and a method using it to Object. Nothing happens until it is executed."

	<sampleInstance>
	^ (self named: 'Add counter')
		  addInstanceVariable: 'counter' to: Object;
		  compile: 'counter ^ counter' in: Object;
		  yourself
]

{ #category : 'instance creation' }
ReCompositeChange class >> named: aString [

	^ self new
		  name: aString;
		  yourself
]

{ #category : 'comparing' }
ReCompositeChange >> = aRefactoryBuilder [
	self class = aRefactoryBuilder class
		ifFalse: [ ^ false ].
	changes size = aRefactoryBuilder changes size
		ifFalse: [ ^ false ].
	changes with: aRefactoryBuilder changes do: [ :first :second |
		first = second
			ifFalse: [ ^ false ] ].
	^ true
]

{ #category : 'accessing' }
ReCompositeChange >> addChange: aRefactoryChange [

	changes add: aRefactoryChange.
	^ aRefactoryChange
]

{ #category : 'refactory - changes' }
ReCompositeChange >> addClassVariable: variableName to: aClass [

	^ self addChange:
		  (changeFactory addClassVariable: variableName to: aClass)
]

{ #category : 'refactory - changes' }
ReCompositeChange >> addInstanceVariable: variableName to: aClass [

	^ self addChange:
		  (changeFactory addInstanceVariable: variableName to: aClass)
]

{ #category : 'refactory - changes' }
ReCompositeChange >> addPackageNamed: aString [

	^ self addChange: (changeFactory addPackageNamed: aString)
]

{ #category : 'refactory - changes' }
ReCompositeChange >> addPool: aPoolVariable to: aClass [

	^ self addChange:
		  (changeFactory addPoolVariable: aPoolVariable to: aClass)
]

{ #category : 'accessing' }
ReCompositeChange >> addProtocolNamed: aString in: aClass [

	^ self addChange:
		  (ReAddProtocolChange addProtocolNamed: aString in: aClass)
]

{ #category : 'refactory - changes' }
ReCompositeChange >> addSlot: aSlot to: aClass [

	^ self addChange: (changeFactory addSlot: aSlot to: aClass)
]

{ #category : 'accessing' }
ReCompositeChange >> changeClass [

	^ self subclassResponsibility
]

{ #category : 'accessing' }
ReCompositeChange >> changeForClass: aClassName selector: aSelector [

	changes reverseDo: [ :each | (each changeForClass: aClassName selector: aSelector) ifNotNil: [ :change | ^ change ] ].
	^ nil
]

{ #category : 'accessing' }
ReCompositeChange >> changeForMetaclass: aClassName selector: aSelector [

	changes reverseDo: [ :each | (each changeForMetaclass: aClassName selector: aSelector) ifNotNil: [ :change | ^ change ] ].
	^ nil
]

{ #category : 'private - inspector accessing' }
ReCompositeChange >> changes [

	^ changes
]

{ #category : 'private - inspector accessing' }
ReCompositeChange >> changes: aCollection [

	changes := aCollection
]

{ #category : 'accessing' }
ReCompositeChange >> changesSize [

	^ changes inject: 0 into: [ :sum :each | sum + each changesSize ]
]

{ #category : 'refactory - changes' }
ReCompositeChange >> changesToDisplayIn: aBrowser [

	^ self changes flatCollect: [:each | each changesToDisplayIn: aBrowser ]
]

{ #category : 'refactory - changes' }
ReCompositeChange >> comment: aString in: aClass [

	^ self addChange: (changeFactory comment: aString in: aClass)
]

{ #category : 'refactory - changes' }
ReCompositeChange >> compile: source in: class [

	^ self addChange: (changeFactory addMethodSource: source in: class)
]

{ #category : 'refactory - changes' }
ReCompositeChange >> compile: source in: class classified: aProtocol [

	^ self addChange:
		  (changeFactory
			   addMethodSource: source
			   in: class
			   classified: aProtocol)
]

{ #category : 'refactory - changes' }
ReCompositeChange >> defineClass: definition [

	^ self addChange: (changeFactory addClassDefinition: definition)
]

{ #category : 'private' }
ReCompositeChange >> executeNotifying: aBlock [

	| undos undo |
	undos := changes collect: [ :each | each executeNotifying: aBlock ].
	undo := self copy.
	undo changes: undos reversed.
	^ undo
]

{ #category : 'comparing' }
ReCompositeChange >> hash [

	^ self class hash bitXor: self changes size hash
]

{ #category : 'initialization' }
ReCompositeChange >> initialize [

	super initialize.
	changes := OrderedCollection new
]

{ #category : 'testing' }
ReCompositeChange >> isInScope: anEnvironment [

	^ self targetsNewClass or: [ anEnvironment includesClass: self changeClass ]
]

{ #category : 'testing' }
ReCompositeChange >> targetsNewClass [

	^ self changeClass isNil
]

{ #category : 'accessing' }
ReCompositeChange >> newName [

	^ self subclassResponsibility
]

{ #category : 'accessing' }
ReCompositeChange >> oldName [

	^ self subclassResponsibility
]

{ #category : 'copying' }
ReCompositeChange >> postCopy [

	super postCopy.
	changes := changes collect: [ :each | each copy ]
]

{ #category : 'printing' }
ReCompositeChange >> printOn: aStream [

	super printOn: aStream.
	name ifNotNil: [ aStream nextPutAll: name ]
]

{ #category : 'accessing' }
ReCompositeChange >> problemCount [

	^ self changesSize
]

{ #category : 'accessing' }
ReCompositeChange >> removeChange: aChange [

	^ changes remove: aChange ifAbsent: [ ]
]

{ #category : 'refactory - changes' }
ReCompositeChange >> removeClass: aClass [

	^ self addChange: (changeFactory removeClassNamed: aClass name)
]

{ #category : 'refactory - changes' }
ReCompositeChange >> removeClassNamed: aSymbol [

	^ self addChange: (changeFactory removeClassNamed: aSymbol)
]

{ #category : 'refactory - changes' }
ReCompositeChange >> removeClassVariable: variableName from: aClass [

	^ self addChange:
		  (changeFactory removeClassVariable: variableName from: aClass)
]

{ #category : 'refactory - changes' }
ReCompositeChange >> removeInstanceVariable: variableName from: aClass [

	^ self addChange:
		  (changeFactory removeInstanceVariable: variableName from: aClass)
]

{ #category : 'refactory - changes' }
ReCompositeChange >> removeMethod: aSelector from: aClass [

	^ self addChange:
		  (changeFactory removeMethod: aSelector from: aClass)
]

{ #category : 'refactory - changes' }
ReCompositeChange >> removePool: aPoolVariable from: aClass [

	^ self addChange:
		  (changeFactory removePoolVariable: aPoolVariable from: aClass)
]

{ #category : 'accessing' }
ReCompositeChange >> removeProtocolNamed: aString in: aClass [
	self flag: #todo.
	"This change is not made via the changefactory!!!"
	^ self addChange: (ReRemoveProtocolChange removeProtocolNamed: aString in: aClass)
]

{ #category : 'accessing' }
ReCompositeChange >> renameChangesForClass: oldClassName to: newClassName [

	^ self copy
		  changes: (self changes collect: [ :each |
					   each renameChangesForClass: oldClassName to: newClassName ]);
		  yourself
]

{ #category : 'refactory - changes' }
ReCompositeChange >> renameClass: class to: newNameLocal [

	^ self addChange: (changeFactory renameClass: class to: newNameLocal)
]

{ #category : 'refactory - changes' }
ReCompositeChange >> renameClassVariable: oldNameLocal to: newNameLocal in: aClass [

	^ self addChange: (changeFactory
			   renameClassVariable: oldNameLocal
			   to: newNameLocal
			   in: aClass)
]

{ #category : 'refactory - changes' }
ReCompositeChange >> renameInstanceVariable: oldNameLocal to: newNameLocal in: aClass [

	^ self addChange: (changeFactory
			   renameInstanceVariable: oldNameLocal
			   to: newNameLocal
			   in: aClass)
]

{ #category : 'accessing' }
ReCompositeChange >> selector: aSelector in: aClass classified: aProtocol [
	self flag: #todo.
	"This change is not made via the changefactory!!!"
	^ self addChange: (ReMethodProtocolChange
							selector: aSelector
							in: aClass
							classified: aProtocol)
]
