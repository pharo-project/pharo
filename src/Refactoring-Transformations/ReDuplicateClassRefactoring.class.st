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
	superclass := aClass superclass ifNil: [
		              self refactoringError: 'The new class'' superclass is missing from the model' ].
	self model defineClass: [ :builder |
		builder
			superclassName: superclass name;
			name: className;
			layout: aClass layoutClass;
			slots: aClass localSlots;
			classSlots: aClass classSide localSlots;
			sharedVariables: aClass classVariableNames;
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
