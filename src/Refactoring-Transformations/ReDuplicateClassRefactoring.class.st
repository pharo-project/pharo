"
I am a refactoring for copy a class.

My preconditions verify, that the copied class exists (in  the current namespace) and that the new copy class name is valid and not yet used as a global variable name.

The refactoring transformation create a new class and copy all instance and class methods of copied class.

Example
---------------
```
	(ReCopyClassRefactoring 
		copyClass: #RBFooLintRuleTestData 
		withName: #RBFooLintRuleTestData1 in: #Example1) execute. 
```

## Implementation

- className refers to a <Symbol> representing the new class to be created.
- aClass is the RefactoringBrowser representation of className.

"
Class {
	#name : 'ReDuplicateClassRefactoring',
	#superclass : 'RBClassRefactoring',
	#instVars : [
		'aClass',
		'packageName',
		'classMethods',
		'instanceMethods',
		'superclassName',
		'packageTagName'
	],
	#category : 'Refactoring-Transformations',
	#package : 'Refactoring-Transformations'
}

{ #category : 'partial instantiation' }
ReDuplicateClassRefactoring class >> copyClass: aClass [

	^ self new
		  initializeWithClass: aClass;
		  yourself
]

{ #category : 'copying' }
ReDuplicateClassRefactoring class >> copyClass: aClass withName: aSymbol [

	^ self new copyClass: aClass withName: aSymbol
]

{ #category : 'copying' }
ReDuplicateClassRefactoring class >> copyClass: aClass withName: copyName in: aSymbol [

	^ (self copyClass: aClass withName: copyName)
		  packageName: aSymbol;
		  yourself
]

{ #category : 'copying' }
ReDuplicateClassRefactoring class >> model: aRBNamespace copyClass: aClass withName: copyName [

	^ (self copyClass: aClass withName: copyName)
		  model: aRBNamespace;
		  yourself
]

{ #category : 'copying' }
ReDuplicateClassRefactoring class >> model: aRBNamespace copyClass: aClass withName: copyName in: aSymbol [

	^ self new
		  model: aRBNamespace;
		  packageName: aSymbol;
		  copyClass: aClass withName: copyName;
		  yourself
]

{ #category : 'preconditions' }
ReDuplicateClassRefactoring >> applicabilityPreconditions [

	^ {
		  (RBCondition isValidClassName: className).
		  (RBCondition isGlobal: className in: self model) not.
		  ((RBCondition withBlock: [ self packageName isNotEmpty ]) errorMacro: 'Invalid package name') }
	  , self newSuperclassPreconditions
]

{ #category : 'transforming' }
ReDuplicateClassRefactoring >> classMethods [

	^ classMethods
		ifNil: [ classMethods := aClass classSide localMethods ].
]

{ #category : 'accessing' }
ReDuplicateClassRefactoring >> classMethods: anObject [

	classMethods := anObject
]

{ #category : 'transforming' }
ReDuplicateClassRefactoring >> copyClass [

	aClass isTrait
		ifTrue: [ self copyTraitDefinition ]
		ifFalse: [ self copyClassDefinition ]
]

{ #category : 'initialization' }
ReDuplicateClassRefactoring >> copyClass: cls withName: aName [

	self className: aName.
	aClass := self classObjectFor: cls
]

{ #category : 'transforming' }
ReDuplicateClassRefactoring >> copyClassDefinition [
	"The copy has the definition of the class, its layout and slots included, so that its slots keep their kinds"

	| superclass |
	superclass := self newSuperclass ifNil: [
		              self refactoringError: 'The new class'' superclass is missing from the model' ].
	self model defineClass: [ :builder |
		builder
			superclassName: superclass name;
			name: className;
			layout: aClass layoutClass;
			slots: aClass localSlots;
			classSlots: aClass classSide localSlots;
			sharedVariables: aClass classVariables;
			sharedPools: aClass sharedPoolNames;
			traitComposition: aClass traitComposition;
			package: self packageName;
			tag: self packageTagName;
			comment: aClass comment ]
]

{ #category : 'transforming' }
ReDuplicateClassRefactoring >> copyMethods: aCollectionOfMethods of: sourceClass in: newClass [
	"Copy aCollectionOfMethods from sourceClass to newClass "

	aCollectionOfMethods do: [ :rbMethod | 
		self generateChangesFor:
			(RBAddMethodTransformation
				model: self model
				sourceCode: rbMethod source
				in: newClass
				withProtocol: rbMethod protocols) ]
]

{ #category : 'copying' }
ReDuplicateClassRefactoring >> copySelectedMethods [
	| newClass |
	
	newClass := self model classNamed: className.
	self copyMethods: self instanceMethods of: aClass in: newClass.
	self copyMethods: self classMethods of: aClass classSide in: newClass classSide
]

{ #category : 'transforming' }
ReDuplicateClassRefactoring >> copyTraitDefinition [

	self model defineTrait: [ :builder |
		builder
			name: className;
			slots: aClass localSlots;
			classSlots: aClass classSide localSlots;
			traitComposition: aClass traitComposition;
			package: self packageName;
			tag: self packageTagName;
			comment: aClass comment ]
]

{ #category : 'initialization' }
ReDuplicateClassRefactoring >> initializeWithClass: cls [

	aClass := self classObjectFor: cls
]

{ #category : 'transforming' }
ReDuplicateClassRefactoring >> instanceMethods [

	^ instanceMethods
		ifNil: [ instanceMethods := aClass localMethods ]
]

{ #category : 'accessing' }
ReDuplicateClassRefactoring >> instanceMethods: anObject [

	instanceMethods := anObject
]

{ #category : 'preconditions' }
ReDuplicateClassRefactoring >> layoutFitsUnder: aSuperclass [
	"Whether the class builder can give the copy its layout under aSuperclass. Only an installed superclass, with the layout the model gives it, has a layout to ask. The layout to try gets an empty scope, because a layout sets the owning class of the slots in its scope"

	| superclassLayout |
	(aSuperclass isDefined and: [ aSuperclass layoutClass = aSuperclass realClass classLayout class ]) ifFalse: [ ^ true ].
	aSuperclass realClass isImmediateClass ifTrue: [ ^ false ].
	superclassLayout := aSuperclass realClass classLayout.
	^ [
	  aClass layoutClass extending: superclassLayout scope: superclassLayout slotScope extend host: nil.
	  true ]
		  on: IncompatibleLayoutConflict
		  do: [ false ]
]

{ #category : 'preconditions' }
ReDuplicateClassRefactoring >> methods: methods use: variableNames missingFrom: aBehavior [
	"None of methods may use a variable of variableNames, which aBehavior does not define"

	^ variableNames asSet sorted collect: [ :name |
		  RBCondition
			  withBlock: [ methods noneSatisfy: [ :each | each refersToVariable: name ] ]
			  errorString: 'A copied method uses ' , name , ', which ' , aBehavior name , ' does not define' ]
]

{ #category : 'accessing' }
ReDuplicateClassRefactoring >> newSuperclass [
	"The superclass of the copy: the one chosen for it, else the class's, looked up in the model of the class as its own superclass is"

	^ superclassName
		  ifNil: [ aClass superclass ]
		  ifNotNil: [ :name | aClass model classNamed: name asSymbol ]
]

{ #category : 'preconditions' }
ReDuplicateClassRefactoring >> newSuperclassPreconditions [
	"The superclass chosen for the copy must be a class that can take its layout, must not define a variable the copy defines, and must define those the copied methods take from the superclass of the class"

	| superclass |
	(superclassName isNil or: [ aClass isTrait ]) ifTrue: [ ^ #(  ) ].
	superclass := self newSuperclass ifNil: [ ^ #(  ) ].
	(superclass isMeta or: [ superclass isTrait ]) ifTrue: [
		^ { (RBCondition withBlock: [ false ] errorString: superclass name , ' cannot be the superclass of a class') } ].
	^ { (RBCondition
		   withBlock: [ self layoutFitsUnder: superclass ]
		   errorString: 'The ' , aClass layoutClass name , ' of the copy cannot extend the layout of ' , superclass name) }
	  , (self variablesDefinedPreconditionsUnder: superclass) , (self variablesUsedPreconditionsUnder: superclass)
]

{ #category : 'accessing' }
ReDuplicateClassRefactoring >> packageName [

	^ packageName ifNil: [ aClass packageName ]
]

{ #category : 'accessing' }
ReDuplicateClassRefactoring >> packageName: anObject [

	packageName := anObject
]

{ #category : 'accessing' }
ReDuplicateClassRefactoring >> packageTagName [

	^ packageTagName
]

{ #category : 'accessing' }
ReDuplicateClassRefactoring >> packageTagName: aString [

	packageTagName := aString
]

{ #category : 'transforming' }
ReDuplicateClassRefactoring >> privateTransform [

	self copyClass.
	self copySelectedMethods
]

{ #category : 'initialization' }
ReDuplicateClassRefactoring >> sourceClass: classToCopy [

	aClass := self classObjectFor: classToCopy
]

{ #category : 'accessing' }
ReDuplicateClassRefactoring >> superclassName: aClassName [ 

	superclassName := aClassName
]

{ #category : 'preconditions' }
ReDuplicateClassRefactoring >> variablesDefinedPreconditionsUnder: aSuperclass [
	"aSuperclass must not define a variable the copy defines"

	^ (aClass localSlots collect: [ :each | (RBCondition definesInstanceVariable: each name in: aSuperclass) not ] as: Array)
	  , (aClass classSide localSlots collect: [ :each | (RBCondition definesInstanceVariable: each name in: aSuperclass classSide) not ] as: Array)
	  , (aClass classVariableNames collect: [ :each | (RBCondition definesClassVariable: each in: aSuperclass) not ] as: Array)
]

{ #category : 'preconditions' }
ReDuplicateClassRefactoring >> variablesUsedPreconditionsUnder: aSuperclass [
	"The copied methods must find under aSuperclass the variables they use from the superclass of the class: they would not compile without them"

	| oldSuperclass lostPools |
	oldSuperclass := aClass superclass ifNil: [ ^ #(  ) ].
	lostPools := oldSuperclass allPoolDictionaryNames reject: [ :each |
		             (aSuperclass definesPoolDictionary: each) or: [ aClass directlyDefinesPoolDictionary: each ] ].
	^ (self methods: self instanceMethods use: (oldSuperclass allInstanceVariableNames reject: [ :each | aSuperclass definesInstanceVariable: each ]) missingFrom: aSuperclass)
	  , (self methods: self classMethods use: (oldSuperclass classSide allInstanceVariableNames reject: [ :each | aSuperclass classSide definesInstanceVariable: each ]) missingFrom: aSuperclass classSide)
	  , (self methods: self instanceMethods , self classMethods use: (oldSuperclass allClassVariableNames reject: [ :each | aSuperclass definesClassVariable: each ]) missingFrom: aSuperclass)
	  , (self methods: self instanceMethods , self classMethods use: (lostPools flatCollect: [ :each | (aClass model classNamed: each) ifNil: [ #(  ) ] ifNotNil: [ :pool | pool classVariableNames ] ]) missingFrom: aSuperclass)
]
