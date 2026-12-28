"
I represent the replacement of one class by its new version in a class modification (`ShClassModification`): the builder of the new class, the old class and its definition, and what the replacement changes.

`ShClassModification>>#build:` creates the new class, then I compare it with the old one (`#compareClassesReplacing:`) and prepare the commit: the migration of the instances when their shape changed (`ShInstanceMigration`), a copy of the old class for the announcements, and what another process could change in the old class until the commit. The builder enhancers get me in `ShDefaultBuilderEnhancer>>#beforeReplacingClass:` and `ShDefaultBuilderEnhancer>>#afterInstallingClass:`. A new class gets a change too, without old definition, for the second one.

## Usage

The commit forwards the old class and metaclass to the new ones: after it, `#oldClass` and `#oldMetaclass` answer the new ones. `#oldDefinition` and `#announcementCopy` keep what they were.

## Variables

### Instance variables

- **builder** (`ShiftClassBuilder`): builds the new class and metaclass.
- **oldClass** (`Class`): the class replaced. nil for a new class.
- **oldMetaclass** (`Metaclass`): its metaclass.
- **oldSuperclass** (`Class`): its superclass before the modification, to move a root to its new superclass.
- **oldDefinition** (`ShClassDefinition`): the definition of the old class, read before the modification. nil for a new class.
- **announcementCopy** (`Class`): a copy of the old class for the announcements, when the modification is announced.
- **instanceShapeChanged** (`Boolean`): whether the instances have another shape; they migrate.
- **classSideShapeChanged** (`Boolean`): whether the class object has another shape.
- **instanceSideChanged** (`Boolean`): whether the modification of the class is announced.
- **classSideChanged** (`Boolean`): whether the modification of the metaclass is announced.
- **definitionChanged** (`Boolean`): whether the definition of the class changed, so that it is written in the sources.
- **instanceMigration** (`ShInstanceMigration`): copies the instances to the new class. nil when their shape did not change.
- **classSideMigration** (`ShSlotMigration`): gives the new class the values of the class-side slots.
- **stateAtPlan** (`OrderedCollection`): what another modification of the old class would change, recorded at the plan and checked at the commit.
- **convertedClassSideValues** (`Array`): the values of the class-side slots and of the class variables that their code converted, before it ran, to know whether they changed since. nil until this code ran.
"
Class {
	#name : 'ShClassChange',
	#superclass : 'Object',
	#instVars : [
		'builder',
		'oldClass',
		'oldMetaclass',
		'oldSuperclass',
		'oldDefinition',
		'announcementCopy',
		'instanceShapeChanged',
		'classSideShapeChanged',
		'instanceSideChanged',
		'classSideChanged',
		'definitionChanged',
		'instanceMigration',
		'stateAtPlan',
		'classSideMigration',
		'convertedClassSideValues'
	],
	#category : 'Shift-ClassBuilder-Installer',
	#package : 'Shift-ClassBuilder',
	#tag : 'Installer'
}

{ #category : 'instance creation' }
ShClassChange class >> builder: aBuilder oldDefinition: aDefinition [
	"aBuilder builds the new class. aDefinition is the definition of the class it replaces, nil for a new class"

	^ self new
		  builder: aBuilder;
		  oldDefinition: aDefinition;
		  yourself
]

{ #category : 'accessing' }
ShClassChange >> announcementCopy [
	"A copy of the old class for the announcements, taken before the commit"

	^ announcementCopy
]

{ #category : 'accessing' }
ShClassChange >> builder [

	^ builder
]

{ #category : 'accessing' }
ShClassChange >> builder: aBuilder [

	builder := aBuilder.
	oldClass := aBuilder oldClass.
	oldClass ifNotNil: [
		oldMetaclass := oldClass class.
		oldSuperclass := oldClass superclass ]
]

{ #category : 'testing' }
ShClassChange >> classSideChanged [
	"Answer whether the modification of the metaclass is announced: its shape or its definition changed"

	^ classSideChanged
]

{ #category : 'private' }
ShClassChange >> classSideSlotsOf: aMetaclass [
	"The slots that the metaclasses of the hierarchy define, the hidden ones first: a visible slot can store its value in a hidden one. Not the slots of the class of the classes, Class or Trait, that the class builder sets itself"

	| classOfClasses slots |
	classOfClasses := aMetaclass superclass.
	[ classOfClasses isMeta ] whileTrue: [ classOfClasses := classOfClasses superclass ].
	slots := (aMetaclass classLayout allSlots reject: [ :slot | slot isVisible ]) , aMetaclass allSlots.
	^ slots reject: [ :slot | classOfClasses hasSlotNamed: slot name ]
]

{ #category : 'private' }
ShClassChange >> classSideValuesToConvert [
	"What the code of the class-side slots and of the class variables converts, to know later whether it changed"

	^ (classSideMigration convertedFieldsOf: oldClass) , (self convertedClassVariablePairs collect: [ :pair | pair key value ])
]

{ #category : 'committing' }
ShClassChange >> classVariablePairs [
	"Each class variable of the old class that the new class keeps, with the new one"

	| newClass |
	newClass := self newClass.
	^ oldClass classVariables select: [ :variable | newClass hasClassVarNamed: variable key ] thenCollect: [ :variable | variable -> (newClass classVariableNamed: variable key) ]
]

{ #category : 'comparing' }
ShClassChange >> compareClassesReplacing: aDictionary [
	"Compare the old class with the new one, built. The definitions of the old class refer to the replacement of the classes that aDictionary maps: a class does not change because the modification replaces a class it refers to.
	The class side changes with its shape and its slots. The data that the builder enhancers add to the class side, such as the trait composition of the metaclass, follows the data of the instance side when both change: then only the class changes"

	| oldInstanceSide newInstanceSide oldClassSide newClassSide instanceSideDefinitionChanged |
	oldInstanceSide := ShClassDefinition new
		                   readInstanceSideFrom: oldClass;
		                   replaceClasses: aDictionary;
		                   yourself.
	newInstanceSide := ShClassDefinition new
		                   readInstanceSideFrom: self newClass;
		                   yourself.
	oldClassSide := ShClassDefinition new
		                readClassSideFrom: oldClass;
		                replaceClasses: aDictionary;
		                yourself.
	newClassSide := ShClassDefinition new
		                readClassSideFrom: self newClass;
		                yourself.
	instanceShapeChanged := self layoutOf: oldClass differsFrom: self newClass.
	classSideShapeChanged := self layoutOf: oldMetaclass differsFrom: self newMetaclass.
	instanceSideDefinitionChanged := (oldInstanceSide hasSameStructureAs: newInstanceSide) not.
	definitionChanged := instanceSideDefinitionChanged or: [ (oldClassSide hasSameStructureAs: newClassSide) not ].
	instanceSideChanged := instanceShapeChanged or: [ instanceSideDefinitionChanged or: [ (self namesSeenBy: oldClass) ~= (self namesSeenBy: self newClass) ] ].
	classSideChanged := classSideShapeChanged or: [
		                    (self slots: oldClassSide classSlots haveSameDefinitionAs: newClassSide classSlots) not or: [
			                    (oldClassSide hasSameExtensionDataAs: newClassSide) not and: [ oldInstanceSide hasSameExtensionDataAs: newInstanceSide ] ] ]
]

{ #category : 'private' }
ShClassChange >> convertValueOf: anOldVariable to: aNewVariable [
	"The new variable writes the value that the old one reads. A variable of the same kind whose value is nil has no value yet, as a lazy variable that was not read: neither does the new one, which can have another default value"

	(anOldVariable class == aNewVariable class and: [ anOldVariable value isNil ]) ifTrue: [ ^ aNewVariable value: nil ].
	aNewVariable write: anOldVariable read
]

{ #category : 'private' }
ShClassChange >> convertedClassVariablePairs [
	"The class variables whose definition changes"

	^ self classVariablePairs reject: [ :pair | pair key hasSameDefinitionAs: pair value ]
]

{ #category : 'committing' }
ShClassChange >> copyClassSideFields [
	"Copy as they are the values of the class-side slots and of the class variables whose definition does not change"

	classSideMigration copyFieldsOf: oldClass to: self newClass.
	self classVariablePairs do: [ :pair | (pair key hasSameDefinitionAs: pair value) ifTrue: [ pair value copyFrom: pair key ] ]
]

{ #category : 'private' }
ShClassChange >> currentState [
	"What another modification of the old class changes: its superclass, its layouts, its subclasses, its variables and its methods"

	| state |
	state := OrderedCollection new.
	state
		add: oldClass superclass;
		add: oldClass classLayout;
		add: oldMetaclass classLayout;
		addAll: oldClass subclasses;
		addAll: oldClass classVariables;
		addAll: oldClass sharedPools.
	{
		oldClass.
		oldMetaclass } do: [ :behavior |
			behavior selectorsAndMethodsDo: [ :selector :method |
				state
					add: selector;
					add: method ] ].
	^ state
]

{ #category : 'testing' }
ShClassChange >> definitionChanged [
	"Answer whether the definition of the class changed, as a class definition shows it, the classes that the modification replaces aside"

	^ definitionChanged
]

{ #category : 'committing' }
ShClassChange >> hasChangedSincePlan [
	"Answer whether another process modified the old class since the plan"

	^ (self is: self currentState identicalTo: stateAtPlan) not
]

{ #category : 'testing' }
ShClassChange >> hasClassSideValues [
	"Answer whether the new class has the current values that #prepareClassSideValues gives"

	^ convertedClassSideValues isNotNil and: [ self is: self classSideValuesToConvert identicalTo: convertedClassSideValues ]
]

{ #category : 'initialization' }
ShClassChange >> initialize [

	super initialize.
	instanceShapeChanged := false.
	classSideShapeChanged := false.
	instanceSideChanged := false.
	classSideChanged := false.
	definitionChanged := false
]

{ #category : 'accessing' }
ShClassChange >> instanceMigration [
	"The migration of the instances of the old class, nil when they keep their shape"

	^ instanceMigration
]

{ #category : 'testing' }
ShClassChange >> instanceSideChanged [
	"Answer whether the modification of the class is announced: its shape, its definition or the names its methods see changed"

	^ instanceSideChanged
]

{ #category : 'private' }
ShClassChange >> is: aCollection identicalTo: anotherCollection [

	aCollection size = anotherCollection size ifFalse: [ ^ false ].
	aCollection with: anotherCollection do: [ :object :otherObject | object == otherObject ifFalse: [ ^ false ] ].
	^ true
]

{ #category : 'testing' }
ShClassChange >> isAnonymous [

	^ oldClass isAnonymous
]

{ #category : 'private' }
ShClassChange >> layoutOf: aBehavior differsFrom: anotherBehavior [
	"Answer whether the instances of anotherBehavior have another shape than the instances of aBehavior: another kind of layout or format, or slots that differ by their name, their definition or their field"

	| slots otherSlots |
	aBehavior classLayout class == anotherBehavior classLayout class ifFalse: [ ^ true ].
	aBehavior format = anotherBehavior format ifFalse: [ ^ true ].
	slots := aBehavior classLayout allSlots.
	otherSlots := anotherBehavior classLayout allSlots.
	slots size = otherSlots size ifFalse: [ ^ true ].
	slots
		with: otherSlots
		do: [ :slot :otherSlot | (slot name = otherSlot name and: [ (slot hasSameDefinitionAs: otherSlot) and: [ slot isVirtual or: [ slot index = otherSlot index ] ] ]) ifFalse: [ ^ true ] ].
	^ false
]

{ #category : 'private' }
ShClassChange >> namesSeenBy: aClass [
	"The names of the class variables and of the shared pools that the methods of aClass see, inherited ones included"

	^ {
		  aClass allClassVarNames asSet.
		  (aClass allSharedPools collect: [ :pool | pool name ] as: Set) }
]

{ #category : 'accessing' }
ShClassChange >> newClass [

	^ builder newClass
]

{ #category : 'accessing' }
ShClassChange >> newMetaclass [

	^ builder newMetaclass
]

{ #category : 'committing' }
ShClassChange >> newObjects [
	"The objects that replace the old objects, in the same order"

	^ {
		  self newClass.
		  self newMetaclass } , (self classVariablePairs collect: [ :pair | pair value ])
]

{ #category : 'accessing' }
ShClassChange >> oldClass [
	"The class replaced. After the commit, it is the new class: the become forwarded it"

	^ oldClass
]

{ #category : 'accessing' }
ShClassChange >> oldDefinition [
	"The definition of the old class, read before the modification. nil for a new class"

	^ oldDefinition
]

{ #category : 'accessing' }
ShClassChange >> oldDefinition: aDefinition [

	oldDefinition := aDefinition
]

{ #category : 'accessing' }
ShClassChange >> oldMetaclass [

	^ oldMetaclass
]

{ #category : 'committing' }
ShClassChange >> oldObjectsToReplace [
	"The old class, its metaclass and the class variables that the new class keeps"

	^ {
		  oldClass.
		  oldMetaclass } , (self classVariablePairs collect: [ :pair | pair key ])
]

{ #category : 'accessing' }
ShClassChange >> oldSuperclass [

	^ oldSuperclass
]

{ #category : 'committing' }
ShClassChange >> prepareClassSideValues [
	"Give the new class the values of the class-side slots and of the class variables that go through their code. This code can do anything, such as change the old class: the new class gets the values again when one of them changed since"

	| newClass values |
	self hasClassSideValues ifTrue: [ ^ self ].
	newClass := self newClass.
	self copyClassSideFields.
	values := self classSideValuesToConvert.
	classSideMigration
		clearConvertedSlotsOf: newClass;
		initializeSlotsOf: newClass;
		convertValuesOf: oldClass to: newClass.
	self convertedClassVariablePairs do: [ :pair | self convertValueOf: pair key to: pair value ].
	convertedClassSideValues := values
]

{ #category : 'preparing' }
ShClassChange >> prepareCommit [
	"Once the new class is built and compared, prepare what the commit needs"

	(instanceSideChanged or: [ classSideChanged ]) ifTrue: [ announcementCopy := oldClass copyForAnnouncement ].
	(instanceShapeChanged and: [ builder builderEnhancer migratesInstancesOf: self ]) ifTrue: [ instanceMigration := ShInstanceMigration from: oldClass to: self newClass ].
	classSideMigration := ShSlotMigration from: oldMetaclass classLayout allSlots to: (self classSideSlotsOf: self newMetaclass).
	stateAtPlan := self currentState
]

{ #category : 'private' }
ShClassChange >> slots: aCollection haveSameDefinitionAs: anotherCollection [

	aCollection size = anotherCollection size ifFalse: [ ^ false ].
	aCollection with: anotherCollection do: [ :slot :otherSlot | (slot hasSameDefinitionAs: otherSlot) ifFalse: [ ^ false ] ].
	^ true
]
