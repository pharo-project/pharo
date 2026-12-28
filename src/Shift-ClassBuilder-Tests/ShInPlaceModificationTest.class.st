"
I test the modifications of a class that `ShiftClassInstaller` makes in place, without rebuilding the class: class variables, shared pools and renames. They keep the methods and the layout of the class and of its subclasses, recompile the methods whose variables change, and refuse what is not valid. A change of variables or pools is announced as a class definition change.

## Variables

### Instance variables

- **classFactory** (`ClassFactoryForTestCase`): creates the classes of a test and removes them in `tearDown`.
- **root** (`Class`): a class with the slots a and b, and the method #a.
- **subclass** (`Class`): a subclass of root with the slot c.
- **announcements** (`OrderedCollection` of `ClassAnnouncement`): the class announcements made during a test.
"
Class {
	#name : 'ShInPlaceModificationTest',
	#superclass : 'TestCase',
	#instVars : [
		'classFactory',
		'root',
		'subclass',
		'announcements'
	],
	#category : 'Shift-ClassBuilder-Tests-Installer',
	#package : 'Shift-ClassBuilder-Tests',
	#tag : 'Installer'
}

{ #category : 'helpers' }
ShInPlaceModificationTest >> announcementsAbout: aClass [

	^ announcements select: [ :announcement | announcement classAffected name = aClass name ] thenCollect: [ :announcement | announcement class ]
]

{ #category : 'helpers' }
ShInPlaceModificationTest >> assertModifiedInPlace: aBlock [
	"aBlock modifies the root class: it must keep its methods and its layout, and announce its new definition. Its subclass is not rebuilt"

	| method layout subclassLayout |
	method := root >> #a.
	layout := root classLayout.
	subclassLayout := subclass classLayout.
	aBlock value.
	self assert: root >> #a identicalTo: method.
	self assert: root classLayout identicalTo: layout.
	self assert: subclass classLayout identicalTo: subclassLayout.
	self assert: (self announcementsAbout: root) asArray equals: {
		ClassModifiedClassDefinition.
		ClassModificationApplied }.
	self assertEmpty: (self announcementsAbout: subclass)
]

{ #category : 'running' }
ShInPlaceModificationTest >> setUp [

	super setUp.
	classFactory := ClassFactoryForTestCase environment: self class environment.
	root := classFactory make: [ :builder | builder slots: #( a b ) ].
	subclass := classFactory make: [ :builder |
		            builder
			            superclass: root;
			            slots: #( c ) ].
	root
		compile: 'a
	^ a'
		classified: 'accessing'.
	announcements := OrderedCollection new.
	SystemAnnouncer uniqueInstance when: ClassAnnouncement send: #add: to: announcements
]

{ #category : 'running' }
ShInPlaceModificationTest >> tearDown [

	SystemAnnouncer uniqueInstance unsubscribe: announcements.
	classFactory cleanUp.
	super tearDown
]

{ #category : 'tests - class variables' }
ShInPlaceModificationTest >> testAddClassVariableModifiesTheClassInPlace [

	self assertModifiedInPlace: [ root addClassVarNamed: #Counter ].
	self assert: (subclass bindingOf: #Counter) identicalTo: (root classVariableNamed: #Counter)
]

{ #category : 'tests - class variables' }
ShInPlaceModificationTest >> testAddClassVariableRefusesANameInUse [

	subclass addClassVarNamed: #Counter.
	announcements removeAll.
	self
		should: [ root addClassVarNamed: #Counter ]
		raise: Error
		whoseDescriptionIncludes: 'Counter is already used as a variable name'
		description: 'A subclass uses the name'.
	self
		should: [ root addClassVarNamed: #Object ]
		raise: Error
		whoseDescriptionIncludes: 'Object is already used as a variable name'
		description: 'A global uses the name'.
	self deny: (root classVarNames includes: #Counter).
	self assertEmpty: announcements
]

{ #category : 'tests - shared pools' }
ShInPlaceModificationTest >> testAddSharedPoolAcceptsTheNameOfAPool [

	root addSharedPool: #TestPool.
	subclass addSharedPoolNamed: 'TestPool'.
	self assert: root sharedPools asArray equals: { TestPool }.
	self assert: subclass sharedPools asArray equals: { TestPool }
]

{ #category : 'tests - shared pools' }
ShInPlaceModificationTest >> testAddSharedPoolDeclaresTheUndeclaredVariablesOfMethods [

	| pool variableName |
	variableName := #ShVariableUndeclaredBeforeThePool.
	pool := classFactory make: [ :builder |
		        builder
			        superclass: SharedPool;
			        sharedVariables: { variableName } ].
	pool writeClassVariableNamed: variableName value: #poolVariable.
	[
		subclass compiler
			permitUndeclared: true;
			protocol: 'accessing';
			install: 'undeclared
	^ ' , variableName.
		self should: [ subclass new perform: #undeclared ] raise: UndeclaredVariableRead.
		root addSharedPool: pool.
		self assert: (subclass new perform: #undeclared) equals: #poolVariable ] ensure: [ root undeclaredRegistry removeKey: variableName ifAbsent: [ ] ]
]

{ #category : 'tests - shared pools' }
ShInPlaceModificationTest >> testAddSharedPoolModifiesTheClassInPlace [

	self assertModifiedInPlace: [ root addSharedPool: TestPool ].
	self assert: root sharedPools asArray equals: { TestPool }.
	self
		should: [ root addSharedPool: TestPool ]
		raise: Error
		whoseDescriptionIncludes: 'already in my shared pool list'
		description: 'A pool is added once'
]

{ #category : 'tests - shared pools' }
ShInPlaceModificationTest >> testAddSharedPoolRecompilesTheBlocksUsingAGlobalItHides [

	| pool globalName |
	globalName := #ShGlobalHiddenByAPool.
	self class environment at: globalName put: #global.
	[
		pool := classFactory make: [ :builder |
			        builder
				        superclass: SharedPool;
				        sharedVariables: { globalName } ].
		pool writeClassVariableNamed: globalName value: #poolVariable.
		subclass
			compile: ('inBlock
	^ [ {1} ] value' format: { globalName })
			classified: 'accessing'.
		subclass
			compile: ('inNestedBlock
	^ [ [ {1} ] value ] value' format: { globalName })
			classified: 'accessing'.
		subclass class
			compile: ('inBlock
	^ [ {1} ] value' format: { globalName })
			classified: 'accessing'.
		root addSharedPool: pool.
		self assert: (subclass new perform: #inBlock) equals: #poolVariable.
		self assert: (subclass new perform: #inNestedBlock) equals: #poolVariable.
		self assert: (subclass perform: #inBlock) equals: #poolVariable ] ensure: [ self class environment removeKey: globalName ]
]

{ #category : 'tests - shared pools' }
ShInPlaceModificationTest >> testAddSharedPoolRecompilesTheMethodsReadingAGlobalItHides [

	| pool globalName |
	globalName := #ShGlobalHiddenByAPool.
	self class environment at: globalName put: #global.
	[
		pool := classFactory make: [ :builder |
			        builder
				        superclass: SharedPool;
				        sharedVariables: { globalName } ].
		pool writeClassVariableNamed: globalName value: #poolVariable.
		subclass
			compile: 'hidden
	^ ' , globalName
			classified: 'accessing'.
		self assert: subclass new hidden equals: #global.
		root addSharedPool: pool.
		self assert: subclass new hidden equals: #poolVariable ] ensure: [ self class environment removeKey: globalName ]
]

{ #category : 'tests - shared pools' }
ShInPlaceModificationTest >> testAddSharedPoolRecompilesTheMethodsReadingAGlobalThatAnInheritedVariableHides [
	"A pool gives the variables of the pools it inherits from too"

	| parentPool pool globalName |
	globalName := #ShGlobalHiddenByAPool.
	self class environment at: globalName put: #global.
	[
		parentPool := classFactory make: [ :builder |
			              builder
				              superclass: SharedPool;
				              sharedVariables: { globalName } ].
		parentPool writeClassVariableNamed: globalName value: #poolVariable.
		pool := classFactory make: [ :builder | builder superclass: parentPool ].
		subclass
			compile: 'hidden
	^ ' , globalName
			classified: 'accessing'.
		root addSharedPool: pool.
		self assert: (subclass new perform: #hidden) equals: #poolVariable ] ensure: [ self class environment removeKey: globalName ]
]

{ #category : 'tests - shared pools' }
ShInPlaceModificationTest >> testAddSharedPoolRecompilesTheMethodsUsingAClassVariableItHides [
	"A class sees its shared pools before the class variables of its superclasses"

	| pool |
	root addClassVariable: #ShHidden => ClassVariable.
	root writeClassVariableNamed: #ShHidden value: #classVariable.
	pool := classFactory make: [ :builder |
		        builder
			        superclass: SharedPool;
			        sharedVariables: #( ShHidden ) ].
	pool writeClassVariableNamed: #ShHidden value: #poolVariable.
	subclass
		compile: 'hidden
	^ ShHidden'
		classified: 'accessing'.
	self assert: (subclass new perform: #hidden) equals: #classVariable.
	subclass addSharedPool: pool.
	self assert: (subclass new perform: #hidden) equals: #poolVariable
]

{ #category : 'tests - shared pools' }
ShInPlaceModificationTest >> testAddSharedPoolRefusesWhatIsNotAPool [

	{
		Dictionary new.
		Object.
		#ShNoPoolHasThisName.
		#Object } do: [ :notAPool |
			self
				should: [ root addSharedPool: notAPool ]
				raise: Error
				whoseDescriptionIncludes: 'is not a shared pool'
				description: 'Only a shared pool is accepted'.
			self assertEmpty: root sharedPools ].
	self assertEmpty: (self announcementsAbout: root)
]

{ #category : 'tests - class variables' }
ShInPlaceModificationTest >> testRemoveClassVariableModifiesTheClassInPlace [

	root addClassVarNamed: #Counter.
	announcements removeAll.
	self assertModifiedInPlace: [ root removeClassVarNamed: #Counter ]
]

{ #category : 'tests - shared pools' }
ShInPlaceModificationTest >> testRemoveSharedPoolAcceptsAPoolWhoseUsedVariablesStayVisible [
	"The class also uses the pool that its pool inherits from"

	| parentPool pool |
	parentPool := classFactory make: [ :builder |
		              builder
			              superclass: SharedPool;
			              sharedVariables: #( ShInheritedPoolVariable ) ].
	parentPool writeClassVariableNamed: #ShInheritedPoolVariable value: #poolVariable.
	pool := classFactory make: [ :builder | builder superclass: parentPool ].
	root
		addSharedPool: pool;
		addSharedPool: parentPool.
	subclass
		compile: 'pooled
	^ ShInheritedPoolVariable'
		classified: 'accessing'.
	root removeSharedPool: pool.
	self assert: root sharedPools asArray equals: { parentPool }.
	self assert: (subclass new perform: #pooled) equals: #poolVariable
]

{ #category : 'tests - shared pools' }
ShInPlaceModificationTest >> testRemoveSharedPoolAcceptsTheNameOfAPool [
	"As the refactoring engine removes a shared pool"

	root addSharedPool: TestPool.
	subclass addSharedPool: TestPool.
	root removeSharedPool: #TestPool.
	subclass removeSharedPool: 'TestPool'.
	self assertEmpty: root sharedPools.
	self assertEmpty: subclass sharedPools
]

{ #category : 'tests - shared pools' }
ShInPlaceModificationTest >> testRemoveSharedPoolModifiesTheClassInPlace [

	root addSharedPool: TestPool.
	announcements removeAll.
	self assertModifiedInPlace: [ root removeSharedPool: TestPool ].
	self assertEmpty: root sharedPools
]

{ #category : 'tests - shared pools' }
ShInPlaceModificationTest >> testRemoveSharedPoolRefusesAPoolStillUsed [

	root addSharedPool: TestPool.
	subclass
		compile: 'pooled
	^ A'
		classified: 'accessing'.
	self
		should: [ root removeSharedPool: TestPool ]
		raise: Error
		whoseDescriptionIncludes: 'A is still used'
		description: 'A method of the subclass uses a variable of the pool'.
	self assert: root sharedPools asArray equals: { TestPool }
]

{ #category : 'tests - shared pools' }
ShInPlaceModificationTest >> testRemoveSharedPoolRefusesAPoolStillUsedOnTheClassSide [

	root addSharedPool: TestPool.
	subclass class
		compile: 'pooled
	^ A'
		classified: 'accessing'.
	self
		should: [ root removeSharedPool: TestPool ]
		raise: Error
		whoseDescriptionIncludes: 'A is still used'
		description: 'A class-side method of the subclass uses a variable of the pool'.
	self assert: root sharedPools asArray equals: { TestPool }
]

{ #category : 'tests - shared pools' }
ShInPlaceModificationTest >> testRemoveSharedPoolRefusesAPoolWithAnInheritedVariableStillUsed [
	"A pool gives the variables of the pools that it inherits from, and of the ones that it uses"

	| parentPool |
	parentPool := classFactory make: [ :builder |
		              builder
			              superclass: SharedPool;
			              sharedVariables: #( ShInheritedPoolVariable ) ].
	{
		(classFactory make: [ :builder | builder superclass: parentPool ]).
		(classFactory make: [ :builder |
			 builder
				 superclass: SharedPool;
				 sharedPools: { parentPool } ]) } do: [ :pool |
			root addSharedPool: pool.
			subclass
				compile: 'pooled
	^ ShInheritedPoolVariable'
				classified: 'accessing'.
			self
				should: [ root removeSharedPool: pool ]
				raise: Error
				whoseDescriptionIncludes: 'ShInheritedPoolVariable is still used'
				description: 'A method uses a variable that the pool gives'.
			self assert: root sharedPools asArray equals: { pool }.
			subclass removeSelector: #pooled.
			root removeSharedPool: pool ]
]

{ #category : 'tests - slots' }
ShInPlaceModificationTest >> testRemoveSlotRefusesASlotOfAnotherClass [

	self
		should: [ subclass removeSlot: (root slotNamed: #a) ]
		raise: Error
		whoseDescriptionIncludes: 'a is not one of my slots'
		description: 'The slot is inherited'.
	self assert: (root localSlots collect: [ :slot | slot name ]) equals: #( a b )
]

{ #category : 'tests - class variables' }
ShInPlaceModificationTest >> testRemoveUsedClassVariableWarnsAndMakesItUndeclared [

	| warning |
	root addClassVarNamed: #Counter.
	root
		compile: 'counter
	^ Counter'
		classified: 'accessing'.
	warning := nil.
	[ root removeClassVarNamed: #Counter ] on: NewUndeclaredWarning do: [ :exception |
		warning := exception.
		exception resume ].
	self assert: warning isNotNil.
	self deny: (root classVarNames includes: #Counter).
	self assert: (root undeclaredRegistry includesKey: #Counter).
	root undeclaredRegistry removeKey: #Counter
]

{ #category : 'tests - rename' }
ShInPlaceModificationTest >> testRenameRefusesAnInvalidOrUsedName [

	| oldName |
	oldName := root name.
	self should: [ root rename: 'lowercase' ] raise: InvalidGlobalName.
	self
		should: [ root rename: subclass name ]
		raise: Error
		whoseDescriptionIncludes: 'already exists'
		description: 'Another class has the name'.
	self assert: root name equals: oldName.
	self assertEmpty: announcements
]

{ #category : 'tests - slots' }
ShInPlaceModificationTest >> testSlotModificationsNeverShareSlotsWithTheReplacedClass [

	{
		[ root addSlot: #z ].
		[ root addInstVarNamed: 'y' ].
		[ root removeSlot: (root slotNamed: #b) ].
		[ root addClassSlot: #classSide ].
		[ root removeClassSlot: (root class slotNamed: #classSide) ] } do: [ :modification |
			| oldSlots |
			oldSlots := root localSlots , root class localSlots.
			modification value.
			root localSlots , root class localSlots do: [ :slot | self deny: (oldSlots anySatisfy: [ :oldSlot | oldSlot == slot ]) ] ]
]
