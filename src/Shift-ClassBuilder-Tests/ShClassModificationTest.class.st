"
I am the superclass of the tests that modify a small hierarchy through the class installer: a root class with two subclasses, possibly with instances. `ClassInvariantChecker` says whether the modification, even a failed one, leaves the hierarchy consistent.

The class installer replaces a rebuilt class by a become, so my variables point to the new classes after a modification.

## Variables

### Instance variables

- **classFactory** (`ClassFactoryForTestCase`): creates the classes and removes them in `tearDown`.
- **root** (`Class`): the root of the hierarchy, with the slots `a` and `b` by default.
- **subclassA** (`Class`): a subclass of `root`, with the slot `c` by default.
- **subclassB** (`Class`): a subclass of `root`, with the slot `d`.
- **instances** (`Array`): one instance of each class of the hierarchy, kept alive so that a modification has instances to migrate. nil until `#createInstancesOfEachClass`.
- **undeclaredNames** (`Set` of `Symbol`): the names of the undeclared variables before the test, so that `tearDown` removes only the ones that the test added.
"
Class {
	#name : 'ShClassModificationTest',
	#superclass : 'TestCase',
	#instVars : [
		'classFactory',
		'root',
		'subclassA',
		'subclassB',
		'instances',
		'undeclaredNames'
	],
	#category : 'Shift-ClassBuilder-Tests-Installer',
	#package : 'Shift-ClassBuilder-Tests',
	#tag : 'Installer'
}

{ #category : 'testing' }
ShClassModificationTest class >> isAbstract [

	^ self == ShClassModificationTest
]

{ #category : 'asserting' }
ShClassModificationTest >> assertHierarchyIsConsistent [

	self assertEmpty: (ClassInvariantChecker violationsOf: self hierarchyClasses)
]

{ #category : 'asserting' }
ShClassModificationTest >> assertInstancesHaveTheFieldsOfTheirClass [
	"An instance that a modification forgot has the new class with the fields of the old one"

	self hierarchyClasses do: [ :class | class allInstances do: [ :instance | self shouldnt: [ instance instVarAt: class instSize ] raise: Error description: 'an instance was not migrated' ] ]
]

{ #category : 'building' }
ShClassModificationTest >> buildHierarchy [

	self buildHierarchyWithRootSlots: #( a b ) subclassASlots: #( c )
]

{ #category : 'building' }
ShClassModificationTest >> buildHierarchyWithRootSlots: rootSlots subclassASlots: subclassASlots [

	root := classFactory make: [ :builder | builder slots: rootSlots ].
	subclassA := classFactory make: [ :builder |
		             builder
			             superclass: root;
			             slots: subclassASlots ].
	subclassB := classFactory make: [ :builder |
		             builder
			             superclass: root;
			             slots: #( d ) ]
]

{ #category : 'building' }
ShClassModificationTest >> createInstancesOfEachClass [

	instances := self hierarchyClasses collect: [ :class | class new ]
]

{ #category : 'fault injection' }
ShClassModificationTest >> failWhenAnnouncing: aClass [
	"Add a subscriber that signals ShInjectedError when the modification of aClass, or of its metaclass, is announced."

	| name |
	name := aClass name.
	self class codeChangeAnnouncer
		when: ClassModificationApplied
		do: [ :announcement | announcement classAffected instanceSide name = name ifTrue: [ ShInjectedError signal: ('a subscriber fails on the modification of {1}' format: { name }) ] ]
		for: self
]

{ #category : 'accessing' }
ShClassModificationTest >> hierarchyClasses [

	^ {
		  root.
		  subclassA.
		  subclassB } copyWithout: nil
]

{ #category : 'modifying' }
ShClassModificationTest >> redefine: aClass slots: aCollection [

	^ self redefine: aClass with: [ :builder | builder slots: aCollection ]
]

{ #category : 'modifying' }
ShClassModificationTest >> redefine: aClass with: aBlock [
	"Modify the class through the class installer, as a class definition does."

	^ aClass classInstaller update: aClass to: aBlock
]

{ #category : 'running' }
ShClassModificationTest >> removeUndeclaredVariablesOfTheTest [
	"A method that uses a removed slot makes it an undeclared variable. The method is gone with the classes of the test."

	| registry |
	registry := self class environment undeclaredRegistry.
	registry keys reject: [ :name | undeclaredNames includes: name ] thenDo: [ :name | registry removeKey: name ]
]

{ #category : 'running' }
ShClassModificationTest >> setUp [

	super setUp.
	classFactory := ClassFactoryForTestCase environment: self class environment.
	undeclaredNames := self class environment undeclaredRegistry keys asSet
]

{ #category : 'helpers' }
ShClassModificationTest >> sourceWithManyLiterals [
	"A message sent after it has an extension in its bytecode, as its selector comes after the 32nd literal"

	^ String streamContents: [ :stream |
		  stream << '{ '.
		  1 to: 40 do: [ :index | stream << '#literal' << index printString << '. ' ].
		  stream << '} size.' ]
]

{ #category : 'running' }
ShClassModificationTest >> tearDown [

	self class codeChangeAnnouncer unsubscribe: self.
	classFactory cleanUp.
	self removeUndeclaredVariablesOfTheTest.
	super tearDown
]
