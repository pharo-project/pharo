"
I am the responsible of installing a class in the system.

I interact with the ShiftClassBuilder to generate the classes.
You can use me as in:

Smalltalk classInstaller make: [ :aBuilder |
		aBuilder
			superclass: Object;
			name: #MyClass;
			slots: #(varA varB);
			category: 'My-Category' ].
		
See that I should never be referenced directly, only through the accessor 
in Smalltalk or in any class in the system. 

The block passed is used to configure the builder. Check ShiftClassBuilder to see the available messages.
When the class replaces an existing class, a ShClassModification modifies it with the classes that refer to it.

I have a subclass to anonymous generate classes, without registering in the environment. 
"
Class {
	#name : 'ShiftClassInstaller',
	#superclass : 'Object',
	#instVars : [
		'builder',
		'sourcesManager'
	],
	#category : 'Shift-ClassBuilder-Installer',
	#package : 'Shift-ClassBuilder',
	#tag : 'Installer'
}

{ #category : 'modifying in place' }
ShiftClassInstaller class >> addClassVariable: aClassVariable to: aClass [

	^ self new addClassVariable: aClassVariable to: aClass
]

{ #category : 'modifying in place' }
ShiftClassInstaller class >> addSharedPool: aPool to: aClass [

	^ self new addSharedPool: aPool to: aClass
]

{ #category : 'examples' }
ShiftClassInstaller class >> example [
	<sampleInstance>
	^ Smalltalk classInstaller make: [ :aSlotClassBuilder |
		aSlotClassBuilder
			superclass: Object;
			name: #MyClass;
			slots: #(varA varB);
			tag: 'ATag';
			package: 'My-Package' ]
]

{ #category : 'building' }
ShiftClassInstaller class >> make: aBlock [
	^ self new make:aBlock
]

{ #category : 'building' }
ShiftClassInstaller class >> remake: aClass basedOn: aBuilder [
	"This sets #markIsInRemake, used by the classBuilder when updating subclasses and Traits users"
	self new
		make: [ :anotherBuilder |
			anotherBuilder fillFor: aClass.
			anotherBuilder installingEnvironment: aBuilder installingEnvironment.
			anotherBuilder buildEnvironment: aBuilder buildEnvironment.
			anotherBuilder markIsInRemake.
			aBuilder propagateChangesTo: anotherBuilder ]
]

{ #category : 'modifying in place' }
ShiftClassInstaller class >> removeClassVariable: aClassVariable from: aClass [

	^ self new removeClassVariable: aClassVariable from: aClass
]

{ #category : 'modifying in place' }
ShiftClassInstaller class >> removeSharedPool: aPool from: aClass [

	^ self new removeSharedPool: aPool from: aClass
]

{ #category : 'modifying in place' }
ShiftClassInstaller class >> rename: aClass to: aString [

	^ self new rename: aClass to: aString
]

{ #category : 'building' }
ShiftClassInstaller class >> update: oldClass to: aBlock [
	^ self new
		fillFor: oldClass;
		make: aBlock
]

{ #category : 'validating' }
ShiftClassInstaller class >> validateClassName: aString [
	"Answer aString as a class name. Signal InvalidGlobalName if it cannot be the name of a class"

	^ (ShClassDefinition new
		   name: aString;
		   yourself) name
]

{ #category : 'modifying in place' }
ShiftClassInstaller >> addClassVariable: aClassVariable to: aClass [
	"Add aClassVariable to aClass. A class variable does not change the shape of a class: aClass is modified in place, it is not rebuilt with its subclasses. Signal an error if its name is already a variable name in aClass or in one of its subclasses"

	| name oldClass |
	name := aClassVariable name asSymbol.
	aClass withAllSubclasses do: [ :subclass |
		(subclass bindingOf: name) ifNotNil: [
			^ aClass error: ('{1} is already used as a variable name in class {2}' format: {
				   name.
				   subclass name }) ] ].
	oldClass := aClass copyForAnnouncement.
	aClass basicDeclareClassVariable: aClassVariable.
	self modified: aClass from: oldClass
]

{ #category : 'modifying in place' }
ShiftClassInstaller >> addSharedPool: aPoolOrName to: aClass [
	"Add a shared pool, a SharedPool subclass or its name, to the shared pools of aClass in place. Signal an error before any change if it is not a shared pool or if it is already one of them. The methods that use a variable that a variable of the pool now hides are recompiled"

	| pool oldClass |
	pool := self sharedPool: aPoolOrName for: aClass.
	(aClass sharedPools includes: pool) ifTrue: [ ^ aClass error: 'This is already in my shared pool list' ].
	oldClass := aClass copyForAnnouncement.
	aClass sharedPools: (aClass sharedPools copyWith: pool) asOrderedCollection.
	self recompileMethodsOf: aClass usingVariablesHiddenBy: pool.
	self modified: aClass from: oldClass
]

{ #category : 'notifications' }
ShiftClassInstaller >> announceModificationOf: aClass from: anAnnouncementCopy [

	aClass codeChangeAnnouncer
		classDefinitionChangedFrom: anAnnouncementCopy to: aClass;
		classModificationAppliedTo: aClass
]

{ #category : 'building' }
ShiftClassInstaller >> bindMethodsOf: aClass [
	"aClass is built to replace the class of the same name: its methods use the binding of this name in the environment, as the methods compiled in an installed class do"

	self updateBindings: (aClass environment bindingOf: aClass name) of: aClass
]

{ #category : 'accessing' }
ShiftClassInstaller >> builder [
	^ builder
]

{ #category : 'private' }
ShiftClassInstaller >> checkNoMethodOf: aClass usesVariablesOf: aPool [
	"Signal an error if a method of aClass or of a subclass, on the instance or the class side, uses a variable that it sees only through aPool in aClass: its class and its superclasses have no other pool that gives this variable"

	| variables |
	variables := self variablesOf: aPool.
	aClass withAllSubclasses do: [ :class |
		| otherPools |
		otherPools := class withAllSuperclasses flatCollect: [ :each | each == aClass ifTrue: [ each sharedPools copyWithout: aPool ] ifFalse: [ each sharedPools ] ].
		variables do: [ :variable |
			((otherPools anySatisfy: [ :pool | (pool bindingOf: variable key) == variable ]) or: [ (class whichMethodsReferTo: variable) isEmpty and: [ (class class whichMethodsReferTo: variable) isEmpty ] ])
				ifFalse: [
					aClass error: ('{1} is still used in code of class {2}' format: {
						 variable key.
						 class name }) ] ] ]
]

{ #category : 'accessing' }
ShiftClassInstaller >> comment: newClass [
	builder comment ifNotNil: [ newClass comment: builder comment stamp: builder commentStamp ]
]

{ #category : 'copying' }
ShiftClassInstaller >> copyObject: oldObject to: newClass [

	| newObject |
	newObject := (newClass isVariable and: [ self oldClass isVariable ])
		             ifTrue: [
			             | createdObject |
			             createdObject := newClass basicNew: oldObject basicSize.
			             "Copying the variabls"
			             1 to: oldObject basicSize do: [ :offset | createdObject basicAt: offset put: (oldObject basicAt: offset) ].
			             createdObject ]
		             ifFalse: [ newClass basicNew ].

	"first initialize all hidden slots"
	newClass classLayout allSlots
		reject: [ :aSlot | aSlot isVisible ]
		thenDo: [ :newHiddenSlot |
			newHiddenSlot initialize: newObject.
			oldObject class slotNamed: newHiddenSlot name ifFound: [ :oldSlot | newHiddenSlot write: (oldSlot read: oldObject) to: newObject ] ].

	"the initialize all visible slots"
	newClass allSlots do: [ :newSlot |
		newSlot initialize: newObject.
		oldObject class slotNamed: newSlot name ifFound: [ :oldSlot |
			newSlot write: (oldSlot read: oldObject) to: newObject ] ].

	"Clearing the readonly-ness in the old objects so the become is able to work"
	oldObject setIsReadOnlyObject: false.

	^ newObject
]

{ #category : 'initialization' }
ShiftClassInstaller >> fillFor: aClassOrTrait [
	builder fillFor: aClassOrTrait
]

{ #category : 'building' }
ShiftClassInstaller >> fixSlotScope: newClass [
	newClass superclass ifNil: [ ^ self ].
	newClass classLayout slotScope ifEmpty: [ ^ self ].

	newClass superclass classLayout slotScope == newClass classLayout slotScope parentScope
		ifFalse: [ newClass classLayout slotScope parentScope: newClass superclass classLayout slotScope ].

	self assert: newClass superclass classLayout slotScope == newClass classLayout slotScope parentScope
]

{ #category : 'initialization' }
ShiftClassInstaller >> initialize [

	super initialize.
	builder := ShiftClassBuilder new
]

{ #category : 'building' }
ShiftClassInstaller >> installInEnvironment: newClass [
	"I only install if there is a name / non anonymous"

	builder name ifNil: [ ^ self ].

	"I only install in the environment if there is not oldClass installed."
	(self installingEnvironment hasClassNamed: builder name) ifFalse: [ self installingEnvironment at: builder name put: newClass ].

	self updateBindings: (self installingEnvironment bindingOf: builder name) of: newClass
]

{ #category : 'building' }
ShiftClassInstaller >> installSubclassInSuperclass: newClass [

	"I only install if there is a name / non anonymous"
	builder name ifNil: [ ^ self ].

	newClass superclass addSubclass: newClass
]

{ #category : 'building' }
ShiftClassInstaller >> installingEnvironment [

	^ builder installingEnvironment
]

{ #category : 'building' }
ShiftClassInstaller >> installingEnvironment: anEnvironment [

	builder installingEnvironment: anEnvironment
]

{ #category : 'migrating' }
ShiftClassInstaller >> invalidateBlockClosuresWithReceivers: receivers [
	| blocksToInvalidate errorCompiledBlock |
	blocksToInvalidate := OrderedCollection streamContents: 
					[:s |
					| receiverSet |
					receiverSet := receivers asIdentitySet.
					FullBlockClosure allSubInstancesDo: 
							[:aBlock |
							(receiverSet includes: aBlock receiver) ifTrue: [s nextPut: aBlock]]].
	blocksToInvalidate ifEmpty: [^self].
	errorCompiledBlock := 
			[self error: 'Receiver is invalid. Original Block cannot be evaluated']
					compiledBlock.
	blocksToInvalidate do: [:e | e compiledBlock: errorCompiledBlock]
]

{ #category : 'building' }
ShiftClassInstaller >> make [
	"A class that replaces an existing class is a class modification: see ShClassModification"

	| newClass |

	builder prepareToBuild.
	builder isRebuild ifTrue: [ ^ (ShClassModification installer: self) apply ].

	newClass := builder buildPrepared.

	self installInEnvironment: newClass.

	self installSubclassInSuperclass: newClass.

	"No class is replaced, but the enhancers of before Pharo 15 got this message for a new class too"
	builder builderEnhancer beforeMigratingClass: builder installer: self.

	newClass class initializeSlots: newClass.

	self tellEnhancerAfterInstalling: (ShClassChange builder: builder oldDefinition: nil).

	newClass removeEmptyProtocols.
	newClass class removeEmptyProtocols.

	self recordSuperclassBindingIn: newClass.
	self storeSourceCodeOf: newClass.
	self updatePackage: newClass.
	self comment: newClass.

	^ newClass
]

{ #category : 'building' }
ShiftClassInstaller >> make: aBlock [

	aBlock value: builder.
	^self makeWithBuilder: builder
]

{ #category : 'initialization' }
ShiftClassInstaller >> makeWithBuilder: aBuilder [

	builder := aBuilder.
	sourcesManager := aBuilder sourcesManager.
	^ self make
]

{ #category : 'migrating' }
ShiftClassInstaller >> migrateClassTo: newClass [
	| slotsToMigrate oldClassVariables newClassVariables|

	"A new class has nothing to migrate, but its class-side slots initialize it, as new initializes the slots of an instance"
	builder isRebuild ifFalse: [ ^ newClass class initializeSlots: newClass ].
	self assert: newClass isNotNil.

	self oldClass superclass removeSubclass: self oldClass.

	newClass subclasses: self oldClass subclasses.

	slotsToMigrate := newClass class allSlots reject:[:e | builder builderEnhancer hasToSkipSlot: e ].
	slotsToMigrate do: [ :newSlot | 
		"the slot might need to initialize the new class"
		newSlot wantsInitialization ifTrue: [ newSlot initialize: newClass ].
		self oldClass class slotNamed: newSlot name ifFound: [ :oldSlot | newSlot write: (oldSlot read: self oldClass) to: newClass ] ].

	oldClassVariables := OrderedCollection new.
	newClassVariables := OrderedCollection new.

	self oldClass classVariables do: [ :oldVar | | newVar |
		(newClass hasClassVarNamed: oldVar key)
			ifTrue: [
				newVar := newClass classVariableNamed: oldVar key.
				newVar write: oldVar read.
				newClassVariables add: newVar.
				oldClassVariables add: oldVar. ]].

	[
		(self builder hasToMigrateInstances)
			ifTrue: [ builder builderEnhancer migrateInstancesTo: newClass installer: self ].

		{ self oldClass. builder oldMetaclass } , oldClassVariables asArray
			elementsForwardIdentityTo: { newClass. builder newMetaclass }, newClassVariables asArray.

		self fixSlotScope: newClass.
		self fixSlotScope: newClass class.

		newClass classPool rehash.
	] valueUninterruptably
]

{ #category : 'migrating' }
ShiftClassInstaller >> migrateInstancesTo: newClass [
	| oldObjects newObjects readOnlyOldObjectsFlags |
	
	builder isRebuild ifFalse: [^ self].
	oldObjects := self oldClass allInstances.
	oldObjects ifEmpty: [ ^ self ].

	readOnlyOldObjectsFlags := OrderedCollection new: oldObjects size.

	newObjects := oldObjects collect: [ :e |
		(readOnlyOldObjectsFlags add: e isReadOnlyObject).
		self copyObject: e to: newClass ].
	
	builder instancesHasShrinked 
		ifTrue: [ self invalidateBlockClosuresWithReceivers: oldObjects ].
	
	oldObjects elementsForwardIdentityTo: newObjects copyHash: true.

	newObjects with: readOnlyOldObjectsFlags do: [ :anObject :aFlag | anObject setIsReadOnlyObject: aFlag ]
]

{ #category : 'private' }
ShiftClassInstaller >> modified: aClass from: anAnnouncementCopy [
	"aClass was modified in place: write its definition in the sources and announce it, as when it is rebuilt"

	self storeSourceCodeOf: aClass.
	self announceModificationOf: aClass from: anAnnouncementCopy
]

{ #category : 'notifications' }
ShiftClassInstaller >> notifyChanges [
	builder notifyChanges
]

{ #category : 'accessing' }
ShiftClassInstaller >> oldClass [
	^ builder oldClass
]

{ #category : 'accessing' }
ShiftClassInstaller >> oldClass: anObject [
	builder oldClass: anObject
]

{ #category : 'accessing' }
ShiftClassInstaller >> packageOrganizer [

	^ builder installingEnvironment organization
]

{ #category : 'private' }
ShiftClassInstaller >> recompileMethodsOf: aClass usingVariablesHiddenBy: aPool [
	"The variables of aPool now hide the variables of the same name that aClass and its subclasses saw before: globals, undeclared variables, class variables of a superclass. The methods that these classes define and that use a hidden variable are recompiled to use the variable of the pool. The builder enhancers update the methods that they install, such as the methods of a trait: recompiled here, they would become methods of the class"

	| names |
	names := (self variablesOf: aPool) collect: [ :variable | variable key ] as: Set.
	names ifEmpty: [ ^ self ].
	aClass withAllSubclasses do: [ :subclass |
		{
			subclass.
			subclass class } do: [ :behavior |
				| selectors localSelectors |
				selectors := self selectorsOf: behavior usingHiddenVariablesNamed: names.
				localSelectors := selectors select: [ :selector | behavior includesLocalSelector: selector ].
				localSelectors do: [ :selector | behavior recompile: selector ].
				selectors size = localSelectors size ifFalse: [ ShDefaultBuilderEnhancer withAllSubclassesDo: [ :enhancer | enhancer reinstallMethodsAddedTo: behavior ] ] ] ]
]

{ #category : 'building' }
ShiftClassInstaller >> recordSuperclassBindingIn: aClass [
	"Keep in aClass the global its definition names its superclass by, when it is a deprecated alias of it, so its definition is shown and saved as written (see Class>>superclassNameForDefinition). Otherwise aClass keeps no binding: a definition that names the superclass by its own name, gives only the superclass, or changes it drops the alias.
	I record it in the final class, after the migration: the migration forwards the old class to the new one, its properties included"

	| binding |
	binding := builder superclassBinding.
	(binding isNotNil and: [ binding isDeprecated and: [ binding value == aClass superclass ] ])
		ifTrue: [ ^ aClass propertyAt: #superclassBinding put: binding ].
	"Only a rebuilt class can have a binding to drop. A new class has none: the bootstrap builds the first classes before the class properties exist"
	builder isRebuild ifTrue: [ aClass removeProperty: #superclassBinding ifAbsent: [  ] ]
]

{ #category : 'modifying in place' }
ShiftClassInstaller >> removeClassVariable: aClassVariable from: aClass [
	"Remove aClassVariable from aClass in place. When methods still use it, a NewUndeclaredWarning is signaled and it becomes an undeclared variable"

	| oldClass |
	oldClass := aClass copyForAnnouncement.
	aClassVariable isReferenced ifTrue: [
		NewUndeclaredWarning signal: aClassVariable name in: aClass name.
		"NOTE: we add ClassVariable to Undeclared, we need to update to UndeclaredVariable"
		aClass undeclaredRegistry add: aClassVariable ].
	aClass classPool removeKey: aClassVariable key.
	aClass classPool ifEmpty: [ aClass classPool: nil ].
	self modified: aClass from: oldClass
]

{ #category : 'modifying in place' }
ShiftClassInstaller >> removeSharedPool: aPoolOrName from: aClass [
	"Remove a shared pool, given or by its name, from the shared pools of aClass in place. Signal an error if it is not one of them, or if a method still uses one of its variables through aClass"

	| pool oldClass |
	pool := aPoolOrName isString ifTrue: [ aClass sharedPools detect: [ :each | each isBehavior and: [ each name = aPoolOrName asSymbol ] ] ifNone: [ aPoolOrName ] ] ifFalse: [ aPoolOrName ].
	(aClass sharedPools includes: pool) ifFalse: [ ^ aClass error: 'the dictionary is not in my pool' ].
	self checkNoMethodOf: aClass usesVariablesOf: pool.
	oldClass := aClass copyForAnnouncement.
	aClass sharedPools remove: pool.
	aClass sharedPools ifEmpty: [ aClass sharedPools: nil ].
	self modified: aClass from: oldClass
]

{ #category : 'modifying in place' }
ShiftClassInstaller >> rename: aClass to: aString [
	"Rename aClass in place: its identity, instances and methods stay. The environment writes the rename in the sources and announces it. Signal an error if aString is not a valid class name or names another global"

	| oldName newName |
	newName := self class validateClassName: aString.
	oldName := aClass name.
	newName = oldName ifTrue: [ ^ aClass ].
	(aClass environment includesKey: newName) ifTrue: [ ^ aClass error: newName , ' already exists' ].
	aClass setName: newName.
	aClass environment renameClass: aClass from: oldName.
	^ aClass
]

{ #category : 'building' }
ShiftClassInstaller >> replaceSuperSendBindingIn: aCompiledBlock of: aClass by: aBinding [
	"A super send in a block pushes a copy of the class binding (see OCIRBytecodeGenerator>>#send:toSuperOf:). The methods of a class are compiled before the class is installed, so this copy is a temporary binding without name. I replace it with a copy of the binding of the installed class, as a compilation in the installed class gives.
	The methods of a metaclass share the anonymous binding of the metaclass (see Metaclass>>#binding): their blocks need no replacement."

	1 to: aCompiledBlock numLiterals - aCompiledBlock literalsToSkip do: [ :index |
		| literal |
		literal := aCompiledBlock literalAt: index.
		(literal isVariableBinding and: [ literal key isNil and: [ literal value == aClass ] ]) ifTrue: [ aCompiledBlock literalAt: index put: aBinding copy ] ]
]

{ #category : 'private' }
ShiftClassInstaller >> selectorsOf: aBehavior usingHiddenVariablesNamed: names [
	"The selectors of the methods that use, in a block too, a variable with one of the names that is not the one aBehavior binds to this name anymore"

	^ aBehavior methods
		  select: [ :method | method hasLiteralSuchThat: [ :literal | literal isVariableBinding and: [ (names includes: literal key) and: [ (aBehavior bindingOf: literal key) ~~ literal ] ] ] ]
		  thenCollect: [ :method | method selector ]
]

{ #category : 'private' }
ShiftClassInstaller >> sharedPool: aPoolOrName for: aClass [
	"Answer the shared pool given or named in the environment of aClass. Signal an error if it is not a shared pool: a dictionary is not one anymore"

	| pool |
	pool := aPoolOrName isString ifTrue: [ aClass environment at: aPoolOrName asSymbol ifAbsent: [ nil ] ] ifFalse: [ aPoolOrName ].
	(pool isBehavior and: [ pool isPool ]) ifFalse: [ ^ aClass error: ('{1} is not a shared pool' format: { aPoolOrName printString }) ].
	^ pool
]

{ #category : 'accessing' }
ShiftClassInstaller >> sourcesManager [

	^ sourcesManager ifNil: [ SourcesManager current ]
]

{ #category : 'building' }
ShiftClassInstaller >> storeSourceCodeOf: newClass [

	self sourcesManager ifNotNil: [ :instance | instance writeClassCreation: newClass ]
]

{ #category : 'building' }
ShiftClassInstaller >> tellEnhancerAfterInstalling: aClassChange [
	"See #tellEnhancerBeforeReplacing: for the second message"

	| enhancer |
	enhancer := aClassChange builder builderEnhancer.
	enhancer afterInstallingClass: aClassChange.
	enhancer afterMigratingClass: aClassChange builder installer: self
]

{ #category : 'building' }
ShiftClassInstaller >> tellEnhancerBeforeReplacing: aClassChange [
	"The second message is the one that the builder enhancers got before Pharo 15: some may still define it, such as the ones of a package that is loaded after this one"

	| enhancer |
	enhancer := aClassChange builder builderEnhancer.
	enhancer beforeReplacingClass: aClassChange.
	enhancer beforeMigratingClass: aClassChange builder installer: self
]

{ #category : 'building' }
ShiftClassInstaller >> updateBindings: aBinding of: newClass [
	newClass methods do: [ :e | e classBinding: aBinding ].
	newClass methods do: [ :method | method allBlocksDo: [ :block | self replaceSuperSendBindingIn: block of: newClass by: aBinding ] ]
]

{ #category : 'notifications' }
ShiftClassInstaller >> updatePackage: aClass [
	"If the package is nil we leave the class unclassified"

	builder package ifNotNil: [ :package | ((self packageOrganizer ensurePackage: package) ensureTag: builder tag) addClass: aClass ]
]

{ #category : 'private' }
ShiftClassInstaller >> variablesOf: aPool [
	"The variables that aPool gives to the classes that use it: the ones it declares and inherits, and the ones of the pools it uses, as #bindingOf: finds them. A pool is a SharedPool subclass, or a dictionary in old code"

	aPool isBehavior ifFalse: [ ^ aPool associations ].
	^ (aPool withAllSuperclasses copyUpTo: SharedPool) flatCollect: [ :pool | pool classVariables , (pool sharedPools flatCollect: [ :usedPool | self variablesOf: usedPool ]) ]
]
