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

{ #category : 'building' }
ShiftClassInstaller class >> update: oldClass to: aBlock [
	^ self new
		fillFor: oldClass;
		make: aBlock
]

{ #category : 'validating' }
ShiftClassInstaller class >> validateClassName: aString [
	ShiftClassBuilder new name: aString
]

{ #category : 'accessing' }
ShiftClassInstaller >> builder [
	^ builder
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
	| newClass |

	[
		newClass := builder build.

		self installInEnvironment: newClass.

		self installSubclassInSuperclass: newClass.

		builder builderEnhancer beforeMigratingClass: builder installer: self.

		builder builderEnhancer migrateToClass: newClass installer: self.

		builder builderEnhancer afterMigratingClass: builder installer: self.

		builder builderEnhancer propagateChangesToRelatedClasses: newClass builder: builder.
		
		"In the case we update the trait composition of the class, we might have to remove empty protocols. We do that after rebuilding the dictionaries so that all selectors are present."

		newClass removeEmptyProtocols.
		newClass class removeEmptyProtocols.
		
	] on: ShNoChangesInClass do:[
		"If there are no changes in the building, I am not building or replacing nothing"
		newClass := self oldClass.
	].

	self recordSuperclassBindingIn: newClass.
	self storeSourceCodeOf: newClass.
	self updatePackage: newClass.
	self comment: newClass.

	self notifyChanges.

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
	| slotsToMigrate oldClassVariables newClassVariables selectorsToFlush |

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

	selectorsToFlush := self selectorsToFlushFor: newClass.

	[
		(self builder hasToMigrateInstances)
			ifTrue: [ builder builderEnhancer migrateInstancesTo: newClass installer: self ].

		{ self oldClass. builder oldMetaclass } , oldClassVariables asArray
			elementsForwardIdentityTo: { newClass. builder newMetaclass }, newClassVariables asArray.

		selectorsToFlush do: [ :selector | selector flushCache ].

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

{ #category : 'building' }
ShiftClassInstaller >> replaceSuperSendBindingIn: aCompiledBlock of: aClass by: aBinding [
	"A super send in a block pushes a copy of the class binding (see OCIRBytecodeGenerator>>#send:toSuperOf:). The methods of a class are compiled before the class is installed, so this copy is a temporary binding without name. I replace it with a copy of the binding of the installed class, as a compilation in the installed class gives.
	The methods of a metaclass share the anonymous binding of the metaclass (see Metaclass>>#binding): their blocks need no replacement."

	1 to: aCompiledBlock numLiterals - aCompiledBlock literalsToSkip do: [ :index |
		| literal |
		literal := aCompiledBlock literalAt: index.
		(literal isVariableBinding and: [ literal key isNil and: [ literal value == aClass ] ]) ifTrue: [ aCompiledBlock literalAt: index put: aBinding copy ] ]
]

{ #category : 'migrating' }
ShiftClassInstaller >> selectorsToFlushFor: newClass [
	"Workaround for https://github.com/pharo-project/pharo-vm/issues/1250: once the old class became newClass, the virtual machine can still run the methods of the old class on the instances of newClass. Flushing their selectors makes it look the methods up again. To remove once the virtual machine is fixed."

	newClass superclass == self oldClass superclass ifTrue: [ ^ self oldClass selectors asSet addAll: newClass selectors; yourself ].

	"The inherited methods change too"
	^ self oldClass allSelectors asSet addAll: newClass allSelectors; yourself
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
ShiftClassInstaller >> updateBindings: aBinding of: newClass [
	newClass methods do: [ :e | e classBinding: aBinding ].
	newClass methods do: [ :method | method allBlocksDo: [ :block | self replaceSuperSendBindingIn: block of: newClass by: aBinding ] ]
]

{ #category : 'notifications' }
ShiftClassInstaller >> updatePackage: aClass [
	"If the package is nil we leave the class unclassified"

	builder package ifNotNil: [ :package | ((self packageOrganizer ensurePackage: package) ensureTag: builder tag) addClass: aClass ]
]
