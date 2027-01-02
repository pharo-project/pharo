"
I am the model of the instance side of a class in a refactoring model. On top of what `RBAbstractClass` provides, I hold what belongs to the instance side only: class variables, shared pools, comment, package and tag, and trait composition, each answered from the real class until a refactoring changes it.

## Examples

```
RBClass instancePoint
```

## Usage

`RBNamespace` creates me together with my `RBMetaclass` and answers me for `classNamed:` (see `RBEntity` and `RBAbstractClass`). My metaclass delegates to me what is shared by both sides, e.g. the class variables (`RBMetaclass>>#classVariableNames`).
"
Class {
	#name : 'RBClass',
	#superclass : 'RBAbstractClass',
	#instVars : [
		'poolDictionaryNames',
		'comment',
		'classPool',
		'packageName',
		'tagName',
		'traitComposition',
		'classVariables'
	],
	#classVars : [
		'LookupComment'
	],
	#category : 'Refactoring-Core-Model',
	#package : 'Refactoring-Core',
	#tag : 'Model'
}

{ #category : 'instance creation' }
RBClass class >> existingNamed: aSymbol [
	^(self named: aSymbol)
		realName: aSymbol;
		yourself
]

{ #category : 'instance creation' }
RBClass class >> existingNamed: aSymbol model: aRBNamespace [
	^ (self named: aSymbol)
		model: aRBNamespace;
		realName: aSymbol;
		yourself
]

{ #category : 'class initialization' }
RBClass class >> initialize [
	LookupComment := Object new
]

{ #category : 'instances' }
RBClass class >> instancePoint [
	"The model of the instance side of the existing class Point. A refactoring gets it from its model (classNamed:) instead."

	<sampleInstance>
	^ self existingNamed: #Point model: self modelOnWholeSystem
]

{ #category : 'instance creation' }
RBClass class >> named: aSymbol [
	^ self new 
		name: aSymbol;
		yourself
]

{ #category : 'variable accessing' }
RBClass >> addClassVariable: aString [
	
	self privateClassVariables add: (ClassVariable named: aString asSymbol).
	model addClassVariable: aString to: self.
	self classPool at: aString put: nil
]

{ #category : 'variable accessing' }
RBClass >> addPoolDictionary: aString [

	self privatePoolDictionaryNames add: aString asSymbol.
	model addPool: aString to: self
]

{ #category : 'adding' }
RBClass >> addProtocolNamed: aString [

	model addProtocolNamed: aString in: self
]

{ #category : 'accessing' }
RBClass >> allClassVariableNames [
	"Returns all the shared variables of the class (e.g. including its superclass)"
	
	| sprClass |
	sprClass := self superclass.
	^ sprClass
		ifNil: [ self classVariableNames ]
		ifNotNil: [ sprClass allClassVariableNames , self classVariableNames ]
]

{ #category : 'accessing' }
RBClass >> allPoolDictionaryNames [

	| sprClass |
	sprClass := self superclass.
	^ sprClass
		ifNil: [ self sharedPoolNames ]
		ifNotNil: [ sprClass allPoolDictionaryNames , self sharedPoolNames ]
]

{ #category : 'accessing' }
RBClass >> classPool [

	^ classPool ifNil: [ classPool := Dictionary new ]
]

{ #category : 'accessing' }
RBClass >> classVariableNames [
	"Returns a copy of the shared variable names of the receiver"
	
	^ self privateClassVariables collect: [ :each | each name ]
]

{ #category : 'accessing' }
RBClass >> classVariableNames: aCollectionOfStrings [
	"Plain class variables of these names"

	self classVariables: (aCollectionOfStrings collect: [ :each | ClassVariable named: each asSymbol ] as: Array)
]

{ #category : 'accessing' }
RBClass >> classVariables [
	"Copies of my class variables, as `Class>>#classVariables` answers them, without their values"

	^ self privateClassVariables collect: [ :each | each copy ]
]

{ #category : 'accessing' }
RBClass >> classVariables: aCollection [
	"Copies of aCollection become my class variables. They hold no value: the model holds definitions, and a copy's value would stay with it"

	classVariables := aCollection
		                  collect: [ :each |
			                  self classPool at: each name put: nil.
			                  each copy
				                  value: nil;
				                  yourself ]
		                  as: OrderedCollection
]

{ #category : 'accessing' }
RBClass >> comment [
	"Compute if necessary the comment, store it and return it"
	
	^ comment = LookupComment
		ifTrue: [
			comment := self isDefined
				ifTrue: [ self realClass comment ]
				ifFalse: [ nil ] ]
		ifFalse: [ comment ]
]

{ #category : 'accessing' }
RBClass >> comment: aString [
	self model changes comment: (comment := aString) in: self
]

{ #category : 'testing' }
RBClass >> directlyDefinesClassVariable: aString [
	"Returns whether the class defines locally the shared variable whose name is given in argument."
	
	^ self classVariableNames includes: aString asSymbol
]

{ #category : 'testing' }
RBClass >> directlyDefinesPoolDictionary: aString [
	^self sharedPoolNames includes: aString asSymbol
]

{ #category : 'testing' }
RBClass >> hasSubclasses [

	^ self subclasses isNotEmpty
]

{ #category : 'initialization' }
RBClass >> initialize [
	"LookupComment is a tag indicating that the comment has not been set."
	
	super initialize.
	comment := LookupComment
]

{ #category : 'accessing' }
RBClass >> instanceSide [

	^ self
]

{ #category : 'testing' }
RBClass >> isEmptyClass [
	"A class is empty when it has no instance variable, shared variables and methods."
	
	^ self classVariableNames isEmpty and: [
				  self instanceVariableNames isEmpty and: [
					  self selectors isEmpty]]
]

{ #category : 'testing' }
RBClass >> isManifest [ 

	^ self superclass isNotNil and: [ self superclass name = #PackageManifest ]

]

{ #category : 'testing' }
RBClass >> isMeta [

	^false
]

{ #category : 'self evaluating' }
RBClass >> isSelfEvaluating [

	^ true
]

{ #category : 'testing' }
RBClass >> isSharedPool [

	^ (self allSuperclasses collect:  [:each | each name]) includes: #SharedPool
]

{ #category : 'accessing' }
RBClass >> methods [

	^ self allMethods asOrderedCollection 
]

{ #category : 'querying' }
RBClass >> methodsUsingClassVariableNamed: aClassVariableName [

	^ (self realClass classVariableNamed: aClassVariableName) usingMethods collect: [ :aMethod |
			|modelClass|
			modelClass := self model classNamed: aMethod methodClass name.
			modelClass methodFor: aMethod selector
		]
]

{ #category : 'accessing' }
RBClass >> packageName [

	^ packageName
]

{ #category : 'accessing' }
RBClass >> packageName: anObject [

	packageName := anObject
]

{ #category : 'accessing' }
RBClass >> packageTagName [
	^ self tagName
]

{ #category : 'accessing' }
RBClass >> poolDictionaryNames [

	^ self privatePoolDictionaryNames copy
]

{ #category : 'accessing' }
RBClass >> poolDictionaryNames: aCollectionOfStrings [
	poolDictionaryNames := (aCollectionOfStrings collect: [:each | each asSymbol]) asOrderedCollection
]

{ #category : 'private' }
RBClass >> privateClassVariables [
	"For a class of the system, copies of its class variables, so that a change in the model never touches the class. They come sorted by name, as `classVarNames` sorts the names"

	^ classVariables ifNil: [
		  self classVariables: (self isDefined
				   ifTrue: [ self realClass classVariables sorted: [ :a :b | a name <= b name ] ]
				   ifFalse: [ #(  ) ]).
		  classVariables ]
]

{ #category : 'private' }
RBClass >> privatePoolDictionaryNames [
	(self isDefined and: [poolDictionaryNames isNil])
		ifTrue:
			[self poolDictionaryNames: (self realClass sharedPools
						collect: [:each | self realClass environment keyAtValue: each])].
	^poolDictionaryNames
]

{ #category : 'private' }
RBClass >> realName: aSymbol [
	self realClass: (self model environment at: aSymbol)
]

{ #category : 'variable accessing' }
RBClass >> removeClassVariable: aString [

	self removeClassVariable: aString ifAbsent: [ NotFound signalFor: aString ]
]

{ #category : 'variable accessing' }
RBClass >> removeClassVariable: aString ifAbsent: aBlock [

	self privateClassVariables
		detect: [ :each | each name = aString asSymbol ]
		ifFound: [ :variable | self privateClassVariables remove: variable ]
		ifNone: aBlock.
	model removeClassVariable: aString from: self
]

{ #category : 'variable accessing' }
RBClass >> removePoolDictionary: aString [
	self privatePoolDictionaryNames remove: aString asSymbol
]

{ #category : 'removing' }
RBClass >> removeProtocolNamed: aString [

	model removeProtocolNamed: aString in: self
]

{ #category : 'variable accessing' }
RBClass >> renameClassVariable: oldName to: newName around: aBlock [
	"The variable keeps its kind and arguments under its new name"

	| index |
	index := self privateClassVariables findFirst: [ :each | each name = oldName asSymbol ].
	self privateClassVariables at: index put: ((self privateClassVariables at: index) copy
			 name: newName;
			 yourself).
	^ self model
		  addChange: (changeFactory renameClassVariable: oldName to: newName in: self)
		  containing: aBlock
]

{ #category : 'accessing' }
RBClass >> sharedPoolNames [

	^self privatePoolDictionaryNames copy
]

{ #category : 'accessing' }
RBClass >> sharedPools [
	^ self allPoolDictionaryNames collect: [ :each | Smalltalk globals at: each asSymbol ifAbsent: [ Dictionary new ] ]
]

{ #category : 'accessing' }
RBClass >> tagName [

	^ tagName
]

{ #category : 'accessing' }
RBClass >> tagName: anObject [

	tagName := anObject
]

{ #category : 'accessing' }
RBClass >> traitComposition [

	^ traitComposition ifNil: [ TaEmptyComposition new ]
]

{ #category : 'accessing' }
RBClass >> traitComposition: aComposition [
	
	traitComposition := aComposition
]
