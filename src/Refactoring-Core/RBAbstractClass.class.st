"
I am the common part of the models of a class (`RBClass`, `RBTrait`) and of a metaclass (`RBMetaclass`, `RBTraitedMetaclass`) in a refactoring model. I answer the questions refactorings ask a class (`selectors`, `methodFor:`, `superclass`, `subclasses`, `instanceVariableNames`, `whichSelectorsReferToInstanceVariable:`, `definesMethod:`, `whoDefinesMethod:`...) as the class is after the changes recorded so far, and I change it through my model (`compile:classified:`, `removeMethod:`, `addInstanceVariable:`, `renameInstanceVariable:to:around:`...).

## Examples

```
RBClass instancePoint
RBMetaclass instancePointClass
```

## Design Rationale

- I keep only the differences with the real class (`realClass`, nil for a new class): new or changed methods in `newMethods`, removed selectors in `removedMethods`, and my own `superclass` and `subclasses` once they are changed. My slots are copies of the real class's, taken when first asked (`privateSlots`), so that the model changes them and never the class. The rest is answered from the real class, converted into model objects of the same namespace (e.g. `superclass` answers `model classFor: realClass superclass`).
- `LookupSuperclass` is a marker meaning ""not changed, ask the real class"", because nil is a valid superclass.
- Each change I make is also recorded by my model (`model compile:in:classified:`, `model removeMethod:from:`...), so the model changes stay in step with what I answer.
- Two class models are equal when they have the same class, name and model.

## Usage

My instances are created by `RBNamespace` (see `RBEntity`): `RBNamespace>>#createNewClassFor:` for existing classes (`existingNamed:model:`), `RBNamespace>>#defineClass:` for new ones (`named:`). A refactoring gets them from the model (`classNamed:`, `metaclassNamed:`, `classFor:`) and never creates them itself. They live as long as their model.

## Invariants and Assumptions

- I always belong to a model (`model`), and the classes I answer (`superclass`, `subclasses`) are models of the same namespace.
- `isDefined` answers whether I model a class that exists in the system (`realClass` is set).
"
Class {
	#name : 'RBAbstractClass',
	#superclass : 'RBEntity',
	#instVars : [
		'name',
		'newMethods',
		'model',
		'superclass',
		'subclasses',
		'removedMethods',
		'realClass',
		'slots',
		'layoutClass'
	],
	#classVars : [
		'LookupSuperclass'
	],
	#category : 'Refactoring-Core-Model',
	#package : 'Refactoring-Core',
	#tag : 'Model'
}

{ #category : 'accessing' }
RBAbstractClass class >> existingNamed: aString [
	^ self subclassResponsibility
]

{ #category : 'class initialization' }
RBAbstractClass class >> initialize [
	LookupSuperclass := Object new
]

{ #category : 'accessing' }
RBAbstractClass class >> named: aString [
	^ self subclassResponsibility
]

{ #category : 'comparing' }
RBAbstractClass >> = aRBClass [
	^self class = aRBClass class
		and: [self name = aRBClass name and: [self model = aRBClass model]]
]

{ #category : 'variable accessing' }
RBAbstractClass >> addInstanceVariable: aString [
	self privateSlots add: (InstanceVariableSlot named: aString).
	model addInstanceVariable: aString to: self
]

{ #category : 'method accessing' }
RBAbstractClass >> addMethod: aRBMethod [

	self newMethods at: aRBMethod selector put: aRBMethod.
	removedMethods ifNotNil: [
		removedMethods remove: aRBMethod selector ifAbsent: [  ] ]
]

{ #category : 'variable accessing' }
RBAbstractClass >> addSlot: aSlot [
	"Add the instance variable aSlot names; the change keeps aSlot's kind and arguments"

	self privateSlots add: aSlot copy.
	model addSlot: aSlot to: self
]

{ #category : 'private' }
RBAbstractClass >> addSubclass: aRBClass [
	self subclasses add: aRBClass
]

{ #category : 'accessing' }
RBAbstractClass >> allClassVariableNames [
	^self subclassResponsibility
]

{ #category : 'accessing' }
RBAbstractClass >> allInstanceVariableNames [

	| sprClass |

	sprClass := self superclass.
	^ sprClass
		ifNil: [ self instanceVariableNames ]
		ifNotNil: [ sprClass allInstanceVariableNames , self instanceVariableNames ]
]

{ #category : 'accessing' }
RBAbstractClass >> allMethods [

	^ self allSelectors
		  collect: [ :selector | self methodFor: selector ]
		  thenSelect: [ :each | each isNotNil ]
]

{ #category : 'accessing' }
RBAbstractClass >> allPoolDictionaryNames [
	^self subclassResponsibility
]

{ #category : 'method accessing' }
RBAbstractClass >> allSelectors [
	| class selectors |
	class := self.
	selectors := Set new.
	[class isNotNil] whileTrue:
			[selectors addAll: class selectors.
			class := class superclass].
	^selectors
]

{ #category : 'accessing' }
RBAbstractClass >> allSubclasses [
	| allSubclasses index |
	index := 1.
	allSubclasses := OrderedCollection withAll: self subclasses.
	[index <= allSubclasses size] whileTrue:
			[allSubclasses addAll: (allSubclasses at: index) subclasses.
			index := index + 1].
	^allSubclasses
]

{ #category : 'enumerating' }
RBAbstractClass >> allSubclassesDo: aBlock [
	"Evaluate the argument, aBlock, for each of the receiver's subclasses."

	self subclassesDo:
		[:cl |
		aBlock value: cl.
		cl allSubclassesDo: aBlock]
]

{ #category : 'accessing' }
RBAbstractClass >> allSuperclasses [
	| supers sprClass |
	supers := OrderedCollection new.
	sprClass := self superclass.
	[sprClass isNotNil] whileTrue:
			[supers add: sprClass.
			sprClass := sprClass superclass].
	^supers
]

{ #category : 'accessing' }
RBAbstractClass >> allSuperclassesUntil: aClass [
	"aClass is excluded."
	| supers sprClass |
	supers := OrderedCollection new.
	sprClass := self superclass.
	[sprClass isNotNil and: [sprClass name ~= aClass name]] whileTrue:
			[supers add: sprClass.
			sprClass := sprClass superclass].
	^supers
]

{ #category : 'accessing' }
RBAbstractClass >> binding [
	^ Smalltalk globals associationAt: self name
]

{ #category : 'method accessing' }
RBAbstractClass >> bindingOf: aString [

	^self realClass bindingOf: aString
]

{ #category : 'testing' }
RBAbstractClass >> canUnderstand: aSelector [
	^self definesMethod: aSelector
]

{ #category : 'printing' }
RBAbstractClass >> canonicalArgumentName [
	| prefix |
	prefix := self name first isVowel
		ifTrue: [ 'an' ]
		ifFalse: [ 'a' ].
	^ prefix, self name
]

{ #category : 'testing' }
RBAbstractClass >> checkSelector: aSelector using: aMatcher [

	| parseTree |
	parseTree := self parseTreeForSelector: aSelector.
	parseTree ifNotNil: [aMatcher executeTree: parseTree].
	^ aMatcher answer
]

{ #category : 'accessing - navigation' }
RBAbstractClass >> classSide [
	"Return the metaclass of the couple class/metaclass. Useful to avoid explicit test."

	^ model metaclassNamed: self name
]

{ #category : 'accessing' }
RBAbstractClass >> classVariableNames [

	^ self subclassResponsibility
]

{ #category : 'method accessing' }
RBAbstractClass >> compile: aString [
	^ self compile: aString withAttributesFrom: (self methodFor: (self parserClass parseMethodPattern: aString))
]

{ #category : 'method accessing' }
RBAbstractClass >> compile: aString classified: aSymbolCollection [
	| change method |
	change := model
				compile: aString
				in: self
				classified: aSymbolCollection.
	method := RBMethod
				for: self
				source: aString
				selector: change selector.
	self addMethod: method.
	^ change
]

{ #category : 'method accessing' }
RBAbstractClass >> compile: aString withAttributesFrom: aRBMethod [

	self compile: aString classified: aRBMethod protocols
]

{ #category : 'method accessing' }
RBAbstractClass >> compileTree: aMethodNode [
	^ (self methodFor: aMethodNode selector) compileTree: aMethodNode
]

{ #category : 'compiling' }
RBAbstractClass >> compiler [

	^ self class compiler
		environment: self environment;
		class: self
]

{ #category : 'transforming' }
RBAbstractClass >> convertMethod: selector using: searchReplacer [

	"Convert the parse tree for selector using the searchReplacer. If a
	change is made then compile it into the changeBuilder."

	| parseTree |

	parseTree := self parseTreeForSelector: selector.
	parseTree ifNil: [ ^ self ].
	( searchReplacer executeTree: parseTree )
		ifTrue: [ self compileTree: searchReplacer tree ]
]

{ #category : 'testing' }
RBAbstractClass >> definesClassVariable: aSymbol [
	"Returns whether the class or its superclasses define a shared variable named: aSymbol"

	self realClass isTrait ifTrue: [ ^ false ].
	(self directlyDefinesClassVariable: aSymbol) ifTrue: [ ^ true ].
	^ self superclass isNotNil
		and: [ self superclass definesClassVariable: aSymbol ]
]

{ #category : 'testing' }
RBAbstractClass >> definesInstanceVariable: aString [

	(self directlyDefinesInstanceVariable: aString) ifTrue: [^true].
	^ self superclass isNotNil
		and: [self superclass definesInstanceVariable: aString]
]

{ #category : 'testing' }
RBAbstractClass >> definesMethod: aSelector [

	(self directlyDefinesMethod: aSelector) ifTrue: [^true].
	^self superclass isNotNil and: [self superclass definesMethod: aSelector]
]

{ #category : 'testing' }
RBAbstractClass >> definesPoolDictionary: aSymbol [
	(self directlyDefinesPoolDictionary: aSymbol) ifTrue: [^true].
	^ self superclass isNotNil
				and: [self superclass definesPoolDictionary: aSymbol]
]

{ #category : 'testing' }
RBAbstractClass >> definesVariable: aVariableName [
	^(self definesClassVariable: aVariableName)
		or: [self definesInstanceVariable: aVariableName]
]

{ #category : 'testing' }
RBAbstractClass >> directlyDefinesClassVariable: aString [
	self subclassResponsibility
]

{ #category : 'testing' }
RBAbstractClass >> directlyDefinesInstanceVariable: aString [
	^self instanceVariableNames includes: aString
]

{ #category : 'testing' }
RBAbstractClass >> directlyDefinesLocalMethod: aSelector [
	self isDefined
		ifTrue:
			[(self hasRemoved: aSelector) ifTrue: [^false].
			(self realClass includesLocalSelector: aSelector) ifTrue: [^true]].
	^ newMethods isNotNil and: [newMethods includesKey: aSelector]
]

{ #category : 'testing' }
RBAbstractClass >> directlyDefinesMethod: aSelector [
	self isDefined
		ifTrue:
			[(self hasRemoved: aSelector) ifTrue: [^false].
			(self realClass includesSelector: aSelector) ifTrue: [^true]].
	^ newMethods isNotNil and: [newMethods includesKey: aSelector]
]

{ #category : 'testing' }
RBAbstractClass >> directlyDefinesPoolDictionary: aString [
	self subclassResponsibility
]

{ #category : 'testing' }
RBAbstractClass >> directlyDefinesVariable: aVariableName [
	^(self directlyDefinesClassVariable: aVariableName)
		or: [self directlyDefinesInstanceVariable: aVariableName]
]

{ #category : 'accessing' }
RBAbstractClass >> environment [

	^ model
		ifNotNil: [ model environment systemDictionary ]
		ifNil: [ self class environment ]
]

{ #category : 'method accessing' }
RBAbstractClass >> existingMethodsThatReferTo: aSymbol [
	| existingMethods |
	existingMethods := self realClass thoroughWhichSelectorsReferTo: aSymbol.
	(newMethods isNil and: [ removedMethods isNil ])
		ifTrue: [ ^ existingMethods ].
	^ existingMethods
		reject: [ :each | (self hasRemoved: each) or: [ self newMethods includesKey: each ] ]
]

{ #category : 'method accessing' }
RBAbstractClass >> existingMethodsThatReferToClassVariable: aString [

	^ self existingMethodsThatReferToSharedVariable: aString 
]

{ #category : 'method accessing' }
RBAbstractClass >> existingMethodsThatReferToInstanceVariable: aString [
	| existingMethods rClass |
	rClass := self realClass. "no idea what we cannot use the variable realClass"
	existingMethods :=  (realClass whichSelectorsAccess: aString) collect: [ :each | realClass >> each ].
	(newMethods isNil and: [ removedMethods isNil ])
		ifTrue: [ ^ existingMethods ].
	^ existingMethods
		reject: [ :each | (self hasRemoved: each) or: [ self newMethods includesKey: each ] ]
]

{ #category : 'method accessing' }
RBAbstractClass >> existingMethodsThatReferToSharedVariable: aString [
	| binding existingMethods |
	binding := (self bindingOf: aString)
		ifNil: [ ^ #() ].
	existingMethods := self realClass whichMethodsReferTo: binding.
	(newMethods isNil and: [ removedMethods isNil ])
		ifTrue: [ ^ existingMethods ].
	^ existingMethods
		reject: [ :each | (self hasRemoved: each) or: [ self newMethods includesKey: each ] ]
]

{ #category : 'method accessing' }
RBAbstractClass >> existingSelectorsThatReferToClassVariable: aString [
	^ self existingSelectorsThatReferToSharedVariable: aString
]

{ #category : 'method accessing' }
RBAbstractClass >> existingSelectorsThatReferToInstanceVariable: aString [
	| existingMethods |
	existingMethods := self realClass
		whichSelectorsAccess: aString.
	(newMethods isNil and: [ removedMethods isNil ])
		ifTrue: [ ^ existingMethods ].
	^ existingMethods
		reject: [ :each | (self hasRemoved: each) or: [ self newMethods includesKey: each ] ]
]

{ #category : 'method accessing' }
RBAbstractClass >> existingSelectorsThatReferToSharedVariable: aString [
	| binding existingMethods |
	binding := (self bindingOf: aString)
		ifNil: [ ^ #() ].
	existingMethods := self realClass whichSelectorsReferTo: binding.
	(newMethods isNil and: [ removedMethods isNil ])
		ifTrue: [ ^ existingMethods ].
	^ existingMethods
		reject: [ :each | (self hasRemoved: each) or: [ self newMethods includesKey: each ] ]
]

{ #category : 'method accessing' }
RBAbstractClass >> firstSuperclassRedefines: aSelector [
	"Return rbClass, if one of your superclasses redefines the method with name, aMethod"
	self allSuperclasses do: [:each |
		(each directlyDefinesMethod: aSelector) ifTrue: [^ each]]
]

{ #category : 'querying' }
RBAbstractClass >> getterMethodFor: aVariableName [
	| matcher candidateGetters |
	matcher := self parseTreeSearcherClass getterMethod: aVariableName.
	candidateGetters := (self definesInstanceVariable: aVariableName)
		ifTrue: [ self whichSelectorsReferToInstanceVariable: aVariableName ]
		ifFalse: [ self whichSelectorsReferToClassVariable: aVariableName ].
	candidateGetters := candidateGetters
		select: [ :each | each numArgs == 0 ].
	^ candidateGetters
		detect: [ :each |
			(self checkSelector: each using: matcher) isNotNil
				and: [ (self subclassRedefines: each) not ] ]
		ifNone: [ nil ]
]

{ #category : 'testing' }
RBAbstractClass >> hasRemoved: aSelector [
	^removedMethods isNotNil and: [removedMethods includes: aSelector]
]

{ #category : 'comparing' }
RBAbstractClass >> hash [
	^self name hash bitXor: self class hash
]

{ #category : 'testing' }
RBAbstractClass >> hierarchyDefinesClassVariable: aString [
	(self definesClassVariable: aString)
		ifTrue: [ ^ true ].
	^ self allSubclasses
		anySatisfy: [ :each | each directlyDefinesClassVariable: aString ]
]

{ #category : 'testing' }
RBAbstractClass >> hierarchyDefinesInstanceVariable: aString [
	(self definesInstanceVariable: aString)
		ifTrue: [ ^ true ].
	^ self allSubclasses
		anySatisfy: [ :each | each directlyDefinesInstanceVariable: aString ]
]

{ #category : 'testing' }
RBAbstractClass >> hierarchyDefinesMethod: aSelector [

	(self definesMethod: aSelector) ifTrue: [ ^ true ].
	(self superclassRedefines: aSelector) ifTrue: [ ^ true ].
	^ self subclassRedefines: aSelector
]

{ #category : 'testing' }
RBAbstractClass >> hierarchyDefinesPoolDictionary: aString [
	(self definesPoolDictionary: aString)
		ifTrue: [ ^ true ].
	^ self allSubclasses
		anySatisfy: [ :each | each directlyDefinesPoolDictionary: aString ]
]

{ #category : 'testing' }
RBAbstractClass >> hierarchyDefinesVariable: aString [
	(self definesVariable: aString)
		ifTrue: [ ^ true ].
	^ self allSubclasses
		anySatisfy: [ :each | each directlyDefinesVariable: aString ]
]

{ #category : 'testing' }
RBAbstractClass >> includesClass: aRBClass [
	| currentClass |
	currentClass := self.
	[currentClass isNotNil and: [currentClass ~= aRBClass]]
		whileTrue: [currentClass := currentClass superclass].
	^currentClass = aRBClass
]

{ #category : 'initialization' }
RBAbstractClass >> initialize [
	super initialize.
	name := #'Unknown Class'
]

{ #category : 'private' }
RBAbstractClass >> innerBindingOf: aSymbol [

	| instanceClass |
	instanceClass := self isMeta
		ifTrue: [ model ifNotNil: [ self instanceSide ] ]
		ifFalse: [ self ].
	instanceClass ifNil: [ ^ nil ].
	(instanceClass privateClassVariables
		detect: [ :each | each name = aSymbol ]
		ifNone: [ nil ]) ifNotNil: [ :variable | ^ variable ].
	(instanceClass sharedPoolNames ifNil: [ #(  ) ]) do: [ :poolName |
		(self environment at: poolName asSymbol ifAbsent: [ nil ]) ifNotNil: [ :pool |
			(pool bindingOf: aSymbol) ifNotNil: [ :binding | ^ binding ] ] ].
	^ instanceClass superclass ifNotNil: [ :sup | sup innerBindingOf: aSymbol ]
]

{ #category : 'accessing - navigation' }
RBAbstractClass >> instanceSide [
	"Return the class of the couple class/metaclass. Useful to avoid explicit test."

	^ model classNamed: self name
]

{ #category : 'accessing' }
RBAbstractClass >> instanceVariableNames [
	^ self privateSlots collect: [ :each | each name ]
]

{ #category : 'accessing' }
RBAbstractClass >> instanceVariableNames: aCollectionOfStrings [
	"Plain instance variables of these names"

	slots := aCollectionOfStrings asOrderedCollection collect: [ :each | InstanceVariableSlot named: each ]
]

{ #category : 'testing' }
RBAbstractClass >> isAbstract [
	(self whichSelectorsReferToSymbol: #subclassResponsibility) 
		ifNotEmpty: [ ^true ].
	model allReferencesToClass: self do: [:each | ^ false].
	^ true
]

{ #category : 'testing' }
RBAbstractClass >> isDefined [
	^self realClass isNotNil
]

{ #category : 'testing' }
RBAbstractClass >> isMeta [
	self subclassResponsibility
]

{ #category : 'accessing' }
RBAbstractClass >> layoutClass [
	"The class of the layout my definition asks for: the real class's layout until the model defines me, then the definition's. The class builder may still make me variable, as a subclass of a variable class"

	^ layoutClass ifNil: [
		  self isDefined
			  ifTrue: [ self realClass classLayout class ]
			  ifFalse: [ FixedLayout ] ]
]

{ #category : 'accessing' }
RBAbstractClass >> layoutClass: aLayoutClass [

	layoutClass := aLayoutClass
]

{ #category : 'accessing' }
RBAbstractClass >> localMethods [

	^ self localSelectors
		  collect: [ :selector | self methodFor: selector ]
		  thenSelect: [ :each | each isNotNil ]
]

{ #category : 'method accessing' }
RBAbstractClass >> localSelectors [
	| selectors |
	selectors := Set new.
	selectors addAll: self newMethods keys.
	self isDefined
		ifTrue:
			[selectors addAll: self realClass localSelectors.
			removedMethods ifNotNil: [removedMethods do: [:each | selectors remove: each ifAbsent: []]]].
	^selectors
]

{ #category : 'accessing' }
RBAbstractClass >> localSlots [
	"Copies of the slots I define myself, without those a trait gives me, as `ClassDescription>>#localSlots` answers them"

	^ self privateSlots select: [ :each | each isDefinedByOwningClass ] thenCollect: [ :each | each copy ]
]

{ #category : 'accessing' }
RBAbstractClass >> localSlots: aCollection [
	"Copies of aCollection become the slots I define myself. I keep those my traits give me, which a class definition does not list"

	slots := (aCollection collect: [ :each | each copy ] as: OrderedCollection)
		         addAll: (self privateSlots reject: [ :each | each isDefinedByOwningClass ]);
		         yourself
]

{ #category : 'private' }
RBAbstractClass >> lookupSlotNamed: aSymbol [

	(self privateSlots
		detect: [ :slot | slot name = aSymbol ]
		ifNone: [ nil ]) ifNotNil: [ :slot | ^ slot ].
	^ self superclass ifNotNil: [ :sup | sup lookupSlotNamed: aSymbol ]
]

{ #category : 'method accessing' }
RBAbstractClass >> lookupVar: aName [

	| symbol |
	symbol := aName asSymbol.
	(self lookupSlotNamed: symbol) ifNotNil: [ :slot | ^ slot ].
	(self innerBindingOf: symbol) ifNotNil: [ :binding | ^ binding ].
	(self environment lookupVar: symbol) ifNotNil: [ :binding | ^ binding ].
	(model isNotNil and: [ model includesClassNamed: symbol ]) ifTrue: [
		^ GlobalVariable key: symbol value: (model classNamed: symbol) ].
	^ nil
]

{ #category : 'method accessing' }
RBAbstractClass >> methodFor: aSelector [

	^ self newMethods at: aSelector ifAbsent: [
		  | class |
		  (self hasRemoved: aSelector) ifTrue: [ ^ nil ].
		  class := self realClass.
		  class ifNil: [ ^ nil ].
		  class compiledMethodAt: aSelector ifPresent: [ :compiledMethod |
			  compiledMethod isFromTrait
				  ifTrue: [ (compiledMethod traitSource hasMethod: aSelector) ifTrue: [ (model classNamed: compiledMethod origin name) methodFor: aSelector ] ]
				  ifFalse: [ RBMethod for: self fromMethod: compiledMethod andSelector: aSelector ] ] ]
]

{ #category : 'accessing' }
RBAbstractClass >> model [
	^model
]

{ #category : 'initialization' }
RBAbstractClass >> model: aRBSmalltalk [
	model := aRBSmalltalk
]

{ #category : 'accessing' }
RBAbstractClass >> name [
	^name
]

{ #category : 'accessing' }
RBAbstractClass >> name: aSymbol [
	name := aSymbol
]

{ #category : 'accessing' }
RBAbstractClass >> newMethods [

	^ newMethods ifNil: [ newMethods := IdentityDictionary new ] ifNotNil: [ newMethods ]
]

{ #category : 'accessing' }
RBAbstractClass >> package [

	| pkgName |
	pkgName := self packageName.
	(model isNotNil and: [ pkgName isNotNil ]) ifTrue: [
		(model packageNamed: pkgName) ifNotNil: [ :pkg | ^ pkg ] ].
	self realClass ifNotNil: [ :cls | ^ cls package ].
	^ RBPackage named: (pkgName ifNil: [ #Unpackaged ])
]

{ #category : 'accessing' }
RBAbstractClass >> packageName [

	^ self subclassResponsibility
]

{ #category : 'method accessing' }
RBAbstractClass >> parseTreeForSelector: aSelector [

	| class method |
	class := self whichClassIncludesSelector: aSelector.
	class ifNil: [ ^ nil ].
	method := class methodFor: aSelector.
	method ifNil: [ ^ nil ].
	^ method parseTree ifNotNil: [ :tree | tree doSemanticAnalysisIn: class ]
]

{ #category : 'accessing' }
RBAbstractClass >> parseTreeSearcherClass [
	^ OCParseTreeSearcher
]

{ #category : 'printing' }
RBAbstractClass >> printOn: aStream [
	aStream nextPutAll: 'rb-', self name
]

{ #category : 'private' }
RBAbstractClass >> privateSlots [
	"For a class of the system, copies of its slots, so that a change in the model never touches the class"

	^ slots ifNil: [
		  slots := self isDefined
			           ifTrue: [ self realClass slots collect: [ :each | each copy ] as: OrderedCollection ]
			           ifFalse: [ OrderedCollection new ] ]
]

{ #category : 'accessing' }
RBAbstractClass >> protocols [

	^ (self allMethods
		flatCollect: [ :each | self protocolsFor: each selector ])
		asOrderedCollection
]

{ #category : 'method accessing' }
RBAbstractClass >> protocolsFor: aSelector [

	| change |

	change := self isMeta
		ifTrue: [ model changes changeForMetaclass: name selector: aSelector ]
		ifFalse: [ model changes changeForClass: name selector: aSelector ].
	^ change
		ifNil: [ self isDefined
				ifTrue: [ Array with: ( RBBrowserEnvironment new whichProtocolIncludes: aSelector in: self realClass ) ]
				ifFalse: [ #(#accessing) ]
			]
		ifNotNil: [ change protocols ]
]

{ #category : 'accessing' }
RBAbstractClass >> realClass [
	^realClass
]

{ #category : 'accessing' }
RBAbstractClass >> realClass: aClass [

	realClass := aClass.
	superclass ifNil: [ superclass := LookupSuperclass ]
]

{ #category : 'accessing' }
RBAbstractClass >> realName: aSymbol [
	^ self subclassResponsibility
]

{ #category : 'variable accessing' }
RBAbstractClass >> removeInstanceVariable: aString [
	self removeInstanceVariable: aString ifAbsent: [ NotFound signalFor: aString ]
]

{ #category : 'variable accessing' }
RBAbstractClass >> removeInstanceVariable: aString ifAbsent: aBlock [
	self privateSlots
		detect: [ :each | each name = aString asSymbol ]
		ifFound: [ :slot | self privateSlots remove: slot ]
		ifNone: aBlock.
	model removeInstanceVariable: aString from: self
]

{ #category : 'method accessing' }
RBAbstractClass >> removeMethod: aSelector [
	self newMethods removeKey: aSelector ifAbsent: [].
	model removeMethod: aSelector from: self.
	self removedMethods add: aSelector
]

{ #category : 'accessing' }
RBAbstractClass >> removeSubclass: aRBClass [
	self subclasses remove: aRBClass ifAbsent: []
]

{ #category : 'accessing' }
RBAbstractClass >> removedMethods [

	^ removedMethods ifNil: [ removedMethods := Set new ] ifNotNil: [ removedMethods ]
]

{ #category : 'variable accessing' }
RBAbstractClass >> renameInstanceVariable: oldName to: newName around: aBlock [
	"The slot keeps its kind and arguments under its new name"

	| index |
	index := self privateSlots findFirst: [ :each | each name = oldName asSymbol ].
	self privateSlots at: index put: ((self privateSlots at: index) copy
			 name: newName;
			 yourself).
	^ self model
		  addChange: (changeFactory
				   renameInstanceVariable: oldName
				   to: newName
				   in: self)
		  containing: aBlock
]

{ #category : 'method accessing' }
RBAbstractClass >> selectors [
	| selectors |
	selectors := Set new.
	selectors addAll: self newMethods keys.
	self isDefined
		ifTrue:
			[selectors addAll: self realClass selectors.
			removedMethods ifNotNil: [removedMethods do: [:each | selectors remove: each ifAbsent: []]]].
	^selectors
]

{ #category : 'querying' }
RBAbstractClass >> setterMethodFor: aVariableName [
	| matcher candidateSetters |
	matcher := self parseTreeSearcherClass setterMethod: aVariableName.
	candidateSetters := (self definesInstanceVariable: aVariableName)
		ifTrue: [ self whichSelectorsReferToInstanceVariable: aVariableName ]
		ifFalse: [ self whichSelectorsReferToClassVariable: aVariableName ].
	candidateSetters := candidateSetters
		select: [ :each | each numArgs == 1 ].
	^ candidateSetters
		detect: [ :each |
			(self checkSelector: each using: matcher) isNotNil
				and: [ (self subclassRedefines: each) not ] ]
		ifNone: [ nil ]
]

{ #category : 'accessing' }
RBAbstractClass >> soleInstance [
	^ self instanceSide
]

{ #category : 'method accessing' }
RBAbstractClass >> sourceCodeFor: aSelector [

	| class |
	class := self whichClassIncludesSelector: aSelector.
	class ifNil: [ ^ nil ].
	^ (class methodFor: aSelector) source
]

{ #category : 'testing' }
RBAbstractClass >> subclassRedefines: aSelector [
	"Return true, if one of your subclasses redefines the method with name, aMethod"

	^ self allSubclasses anySatisfy: [ :each | each directlyDefinesMethod: aSelector ]
]

{ #category : 'accessing' }
RBAbstractClass >> subclasses [

	^ subclasses
		ifNil: [ subclasses := self isDefined
				ifTrue: [ ( ( self realClass subclasses collect: [ :each | model classFor: each ] )
						reject: [ :each | each isNil ] ) asOrderedCollection
					]
				ifFalse: [ OrderedCollection new ]
			]
		ifNotNil: [ subclasses ]
]

{ #category : 'enumerating' }
RBAbstractClass >> subclassesDo: aBlock [
	self subclasses do: aBlock
]

{ #category : 'accessing' }
RBAbstractClass >> superclass [
	
	^superclass == LookupSuperclass
		ifTrue: [model classFor: self realClass superclass]
		ifFalse: [superclass]
]

{ #category : 'private' }
RBAbstractClass >> superclass: aRBClass [
	self superclass ifNotNil: [self superclass removeSubclass: self].
	superclass := aRBClass.
	superclass ifNotNil: [superclass addSubclass: self]
]

{ #category : 'testing' }
RBAbstractClass >> superclassRedefines: aSelector [
	"Return true, if one of your superclasses redefines the method with name, aMethod"

	^ self allSuperclasses anySatisfy: [ :each | each directlyDefinesMethod: aSelector ]
]

{ #category : 'variable accessing' }
RBAbstractClass >> typeOfClassVariable: aSymbol [
	^model classNamed: #Object
]

{ #category : 'testing' }
RBAbstractClass >> whichClassIncludesSelector: aSelector [
	"Answer the class on the receiver's superclass chain where the
	argument, aSymbol (a message selector), will be found. Answer nil if none found."
	
	(self directlyDefinesMethod: aSelector) ifTrue: [ ^ self ].
	^ self superclass ifNotNil: [
		  self superclass whichClassIncludesSelector: aSelector ]
]

{ #category : 'method accessing' }
RBAbstractClass >> whichMethodsReferToInstanceVariable: aString [

	| methods |
	methods := Set new.
	newMethods
		ifNotNil: [ newMethods
				do: [ :each |
					( each refersToVariable: aString )
						ifTrue: [ methods add: each  ]
					]
			].
	self isDefined
		ifTrue: [ methods addAll: ( self existingMethodsThatReferToInstanceVariable: aString ) ].
	^ methods
]

{ #category : 'method accessing' }
RBAbstractClass >> whichMethodsReferToSharedVariable: aString [

	| methods |
	methods := Set new.
	newMethods
		ifNotNil: [ newMethods
				do: [ :each |
					( each refersToVariable: aString )
						ifTrue: [ methods add: each  ]
					]
			].
	self isDefined
		ifTrue: [ methods addAll: ( self existingMethodsThatReferToSharedVariable: aString ) ].
	^ methods
]

{ #category : 'method accessing' }
RBAbstractClass >> whichSelectorsReferToClass: aRBClass [

	| selectors |

	selectors := Set new.
	newMethods
		ifNotNil: [ newMethods
				do: [ :each |
					( each refersToClassNamed: aRBClass name )
						ifTrue: [ selectors add: each selector ]
					]
			].
	( self isDefined and: [ aRBClass isDefined ] )
		ifTrue: [ selectors addAll: ( self existingMethodsThatReferTo: aRBClass binding ).
			selectors addAll: ( self existingMethodsThatReferTo: aRBClass name )
			].
	^ selectors
]

{ #category : 'method accessing' }
RBAbstractClass >> whichSelectorsReferToClassVariable: aString [

	| selectors |
	selectors := Set new.
	newMethods ifNotNil: [
		newMethods do: [ :each |
			(each refersToVariable: aString) ifTrue: [
				selectors add: each selector ] ] ].
	self isDefined ifTrue: [
		selectors addAll:
			(self existingSelectorsThatReferToClassVariable: aString) ].
	^ selectors
]

{ #category : 'method accessing' }
RBAbstractClass >> whichSelectorsReferToInstanceVariable: aString [

	| selectors |
	selectors := Set new.
	newMethods
		ifNotNil: [ newMethods
				do: [ :each |
					( each refersToVariable: aString )
						ifTrue: [ selectors add: each selector ]
					]
			].
	self isDefined
		ifTrue: [ selectors addAll: ( self existingSelectorsThatReferToInstanceVariable: aString ) ].
	^ selectors
]

{ #category : 'method accessing' }
RBAbstractClass >> whichSelectorsReferToSharedVariable: aString [

	| selectors |
	selectors := Set new.
	newMethods ifNotNil: [
		newMethods do: [ :each |
			(each refersToVariable: aString) ifTrue: [
				selectors add: each selector ] ] ].
	self isDefined ifTrue: [
		selectors addAll:
			(self existingSelectorsThatReferToSharedVariable: aString) ].
	^ selectors
]

{ #category : 'method accessing' }
RBAbstractClass >> whichSelectorsReferToSymbol: aSymbol [

	| selectors |

	selectors := Set new.
	newMethods
		ifNotNil: [ newMethods
				do: [ :each |
					( each refersToSymbol: aSymbol )
						ifTrue: [ selectors add: each selector ]
					]
			].
	self isDefined
		ifTrue: [ selectors addAll: ( self existingMethodsThatReferTo: aSymbol ) ].
	^ selectors
]

{ #category : 'variable accessing' }
RBAbstractClass >> whoDefinesClassVariable: aString [
	| sprClass |
	(self directlyDefinesClassVariable: aString) ifTrue: [ ^ self ].
	sprClass := self superclass.
	^ sprClass ifNotNil: [ sprClass whoDefinesClassVariable: aString ]
]

{ #category : 'variable accessing' }
RBAbstractClass >> whoDefinesInstanceVariable: aString [
	| sprClass |
	(self directlyDefinesInstanceVariable: aString) ifTrue: [ ^ self ].
	sprClass := self superclass.
	^ sprClass ifNotNil: [ sprClass whoDefinesInstanceVariable: aString ]
]

{ #category : 'accessing' }
RBAbstractClass >> withAllSubclasses [
	^ self allSubclasses
		add: self;
		yourself
]

{ #category : 'accessing' }
RBAbstractClass >> withAllSuperclasses [
	^ self allSuperclasses
		add: self;
		yourself
]

{ #category : 'accessing' }
RBAbstractClass >> withAllSuperclassesUntil: aClass [
	"Excluding aClass"
	
	^ (self allSuperclassesUntil: aClass)
		add: self;
		yourself
]
