"
I test `ShClassDefinition`: how it reads an existing class, how it compares two definitions, and how its copies stay independent.

## Variables

### Instance variables

- **classFactory** (`ClassFactoryForTestCase`): creates the classes of a test and removes them in `tearDown`.
"
Class {
	#name : 'ShClassDefinitionTest',
	#superclass : 'TestCase',
	#instVars : [
		'classFactory'
	],
	#category : 'Shift-ClassBuilder-Tests-Base',
	#package : 'Shift-ClassBuilder-Tests',
	#tag : 'Base'
}

{ #category : 'helpers' }
ShClassDefinitionTest >> newDefinitionNamed: aSymbol [

	^ ShClassDefinition new
		  name: aSymbol;
		  superclass: Object;
		  slots: #( a b );
		  classVariables: #( First Second );
		  package: classFactory packageName;
		  comment: 'A comment';
		  commentStamp: 'A stamp';
		  yourself
]

{ #category : 'helpers' }
ShClassDefinitionTest >> newFullClass [
	"A class that has a value in every part of a definition"

	| superclass class |
	superclass := classFactory make: [ :builder | builder slots: #( inherited ) ].
	class := classFactory make: [ :builder |
		         builder
			         superclass: superclass;
			         slots: {
				         #a.
				         (#b => SlotWithInitForTest) };
			         classSlots: #( classSide );
			         sharedVariables: #( Counter );
			         sharedPools: #( TestPool );
			         tag: 'Definition' ].
	class
		comment: 'A full class' stamp: 'Someone 1/1/2026 12:00';
		writeClassVariableNamed: #Counter value: 42.
	^ class
]

{ #category : 'running' }
ShClassDefinitionTest >> setUp [

	super setUp.
	classFactory := ClassFactoryForTestCase environment: self class environment
]

{ #category : 'running' }
ShClassDefinitionTest >> tearDown [

	classFactory cleanUp.
	super tearDown
]

{ #category : 'tests - comparing' }
ShClassDefinitionTest >> testClassVariablesAreComparedInAnyOrder [

	| definition |
	definition := self newDefinitionNamed: #ShDefinitionCompared.
	self
		assert: (definition copy
			 classVariables: #( Second First );
			 yourself)
		equals: definition
]

{ #category : 'tests - copying' }
ShClassDefinitionTest >> testClassesBuiltFromOneDefinitionShareNoVariable [

	| definition first second |
	definition := self newDefinitionNamed: classFactory newBehaviorName.
	first := classFactory make: [ :builder | builder definition: definition ].
	second := classFactory make: [ :builder |
		          builder
			          definition: definition;
			          name: classFactory newBehaviorName ].
	self deny: (first classVariableNamed: #First) identicalTo: (second classVariableNamed: #First).
	self deny: (first slotNamed: #a) identicalTo: (second slotNamed: #a).
	self assert: (first slotNamed: #a) owningClass identicalTo: first.
	self assert: (second slotNamed: #a) owningClass identicalTo: second
]

{ #category : 'tests - copying' }
ShClassDefinitionTest >> testCopyIsIndependent [

	| definition copy |
	definition := self newDefinitionNamed: #ShDefinitionCopied.
	copy := definition copy.
	copy
		slots: #( c );
		extendedClass: Object.
	self assert: (definition slots collect: [ :slot | slot name ]) equals: #( a b ).
	self assert: definition extendedClass isNil.
	definition copy slots with: definition slots do: [ :slot :original | self deny: slot identicalTo: original ].
	definition copy classVariables with: definition classVariables do: [ :variable :original | self deny: variable identicalTo: original ]
]

{ #category : 'tests - comparing' }
ShClassDefinitionTest >> testDefinitionsOfTheSameClassAreEqual [

	| class definition |
	class := self newFullClass.
	definition := ShClassDefinition fromClass: class.
	self assert: definition equals: (ShClassDefinition fromClass: class).
	self assert: definition hash equals: (ShClassDefinition fromClass: class) hash.
	self assert: definition equals: definition copy
]

{ #category : 'tests - comparing' }
ShClassDefinitionTest >> testEachPartOfTheDefinitionIsCompared [

	| definition |
	definition := self newDefinitionNamed: #ShDefinitionCompared.
	{
		[ :copy | copy name: #ShOtherDefinition ].
		[ :copy | copy superclass: Error ].
		[ :copy | copy superclassBinding: (DeprecatedVariable key: #ShOldObject value: Object) ].
		[ :copy | copy metaSuperclass: Extension ].
		[ :copy | copy layoutClass: VariableLayout ].
		[ :copy | copy slots: #( b a ) ].
		[ :copy | copy classSlots: #( a ) ].
		[ :copy | copy classVariables: #( First ) ].
		[ :copy |
			copy classVariables: {
				#First.
				(#Second => ShTestClassVariable) } ].
		[ :copy | copy sharedPools: #( TestPool ) ].
		[ :copy | copy package: 'Another' ].
		[ :copy | copy tag: 'Another' ].
		[ :copy | copy comment: 'Another comment' ].
		[ :copy | copy comment: '' ].
		[ :copy | copy commentStamp: 'Another stamp' ].
		[ :copy | copy installingEnvironment: SystemEnvironment new ].
		[ :copy | copy buildEnvironment: SystemEnvironment new ].
		[ :copy | copy extendedClass: Object ] } do: [ :change |
			| changed |
			changed := definition copy.
			change value: changed.
			self deny: changed equals: definition ]
]

{ #category : 'tests - reading' }
ShClassDefinitionTest >> testFromClassCopiesTheSlotsAndTheClassVariables [
	"They belong to the class: a definition never shares them with it"

	| class definition |
	class := self newFullClass.
	definition := ShClassDefinition fromClass: class.
	definition slots with: class localSlots do: [ :slot :classSlot | self deny: slot identicalTo: classSlot ].
	definition classSlots with: class class localSlots do: [ :slot :classSlot | self deny: slot identicalTo: classSlot ].
	definition classVariables with: class classVariables do: [ :variable :classVariable | self deny: variable identicalTo: classVariable ]
]

{ #category : 'tests - reading' }
ShClassDefinitionTest >> testFromClassOfARootReadsTheSuperclassOfItsMetaclass [

	| root definition |
	root := classFactory make: [ :builder | builder superclass: nil ].
	definition := ShClassDefinition fromClass: root.
	self assert: definition superclass isNil.
	self assert: definition superclassName isNil.
	self assert: definition metaSuperclass identicalTo: root class superclass.
	self
		assert: (definition
			 superclass: Object;
			 metaSuperclass)
		identicalTo: Object class
]

{ #category : 'tests - reading' }
ShClassDefinitionTest >> testFromClassOfAnExtensionReadsTheClassItExtends [

	| extension |
	extension := classFactory make: [ :builder |
		             builder
			             beExtension;
			             extendedClass: Object ].
	self assert: (ShClassDefinition fromClass: extension) extendedClass identicalTo: Object.
	self assert: (ShClassDefinition fromClass: Object) extendedClass isNil
]

{ #category : 'tests - reading' }
ShClassDefinitionTest >> testFromClassOfAnUnpackagedClassHasNoPackage [

	self assert: (ShClassDefinition fromClass: Object newAnonymousSubclass) package isNil
]

{ #category : 'tests - reading' }
ShClassDefinitionTest >> testFromClassReadsTheWholeDefinition [

	| class definition |
	class := self newFullClass.
	definition := ShClassDefinition fromClass: class.
	self assert: definition name equals: class name.
	self assert: definition superclass identicalTo: class superclass.
	self assert: definition superclassName equals: class superclass name.
	self assert: definition metaSuperclass identicalTo: class superclass class.
	self assert: definition layoutClass identicalTo: FixedLayout.
	self assert: (definition slots collect: [ :slot | slot name ]) equals: #( a b ).
	self assert: definition slots second class identicalTo: SlotWithInitForTest.
	self assert: (definition classSlots collect: [ :slot | slot name ]) equals: #( classSide ).
	self assert: (definition classVariables collect: [ :variable | variable name ]) equals: #( Counter ).
	self assert: definition sharedPools equals: #( TestPool ).
	self assert: definition package equals: classFactory packageName.
	self assert: definition tag equals: 'Definition'.
	self assert: definition comment equals: 'A full class'.
	self assert: definition commentStamp equals: 'Someone 1/1/2026 12:00'.
	self assert: definition installingEnvironment identicalTo: class environment
]

{ #category : 'tests - comparing' }
ShClassDefinitionTest >> testMetadataNotGivenDiffersFromGivenMetadata [
	"If nil matched any value, two definitions equal to a third one could differ from each other. The definitions still have the same structure"

	| definition |
	definition := (self newDefinitionNamed: #ShDefinitionCompared) tag: 'Tag'.
	{
		[ :copy | copy package: nil ].
		[ :copy | copy tag: nil ].
		[ :copy | copy comment: nil ].
		[ :copy | copy commentStamp: nil ] } do: [ :change |
			| changed |
			changed := definition copy.
			change value: changed.
			self deny: changed equals: definition.
			self deny: definition equals: changed.
			self assert: (changed hasSameStructureAs: definition) ]
]

{ #category : 'tests - comparing' }
ShClassDefinitionTest >> testPackageAndTagNamesCanBeSymbolsOrStrings [

	| definition |
	definition := (self newDefinitionNamed: #ShDefinitionCompared) tag: 'Tag'.
	self assert: definition equals: (definition copy
		 package: definition package asSymbol;
		 tag: #Tag;
		 yourself)
]

{ #category : 'tests - reading' }
ShClassDefinitionTest >> testRootClassGivenASuperclassGetsItsMetaclass [

	| root |
	root := classFactory make: [ :builder | builder superclass: nil ].
	root superclass: Object.
	self assert: root superclass identicalTo: Object.
	self assert: root class superclass identicalTo: Object class
]

{ #category : 'tests - comparing' }
ShClassDefinitionTest >> testSlotsAndClassVariablesAreComparedByTheirDefinition [
	"Not by Slot>>#=, which compares the index of an installed slot, nor by the value of a class variable"

	| class definition |
	class := classFactory make: [ :builder |
		         builder
			         slots: #( a b );
			         sharedVariables: #( Counter ) ].
	class writeClassVariableNamed: #Counter value: 42.
	definition := (ShClassDefinition fromClass: class)
		              slots: #( a b );
		              classVariables: #( Counter );
		              yourself.
	self deny: (ShClassDefinition fromClass: class) slots first equals: definition slots first.
	self assert: (ShClassDefinition fromClass: class) equals: definition.
	definition slots: {
		#a.
		(#b => SlotWithInitForTest) }.
	self deny: (ShClassDefinition fromClass: class) equals: definition
]

{ #category : 'tests - comparing' }
ShClassDefinitionTest >> testUnchangedClassHasTheStructureOfItsFluidDefinition [

	| class |
	class := classFactory make: [ :builder |
		         builder
			         slots: #( a );
			         sharedVariables: #( Zeta Alpha Mu ) ].
	self assert: ((ShClassDefinition fromClass: class) hasSameStructureAs: (ShiftClassBuilder new
			  fillFor: class;
			  sharedVariables: #( Alpha Mu Zeta );
			  comment: nil;
			  definition))
]
