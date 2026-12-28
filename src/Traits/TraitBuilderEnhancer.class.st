"
I am here to extend the ShiftClassBuilder when creating a Trait or TraitedClass.
My class side method #isApplicableFor: is responsible of detecting if we are creating a trait or a class using a trait.

I create the new class using the TraitedMetaclass or MetaclassForTraits.
I inject the methods from TraitedClass to the generated metaclass. 

Also I add all the slots and methods in the trait composition.
"
Class {
	#name : 'TraitBuilderEnhancer',
	#superclass : 'ShDefaultBuilderEnhancer',
	#instVars : [
		'builder',
		'shouldUpdateSubclassesMethodDictionaries'
	],
	#category : 'Traits-Class-Builder',
	#package : 'Traits',
	#tag : 'Class-Builder'
}

{ #category : 'class modifications' }
TraitBuilderEnhancer class >> classesReferringTo: aClass [
	"The users of a trait install its methods and its slots: a modification that rebuilds the trait rebuilds them"

	aClass isTrait ifFalse: [ ^ #(  ) ].
	^ aClass users , aClass class users collect: [ :user | user instanceSide ] as: IdentitySet
]

{ #category : 'testing' }
TraitBuilderEnhancer class >> isApplicableFor: aBuilder [

	aBuilder metaSuperclass = Trait ifTrue: [ ^ true ].
	aBuilder oldClass class superclass = Trait ifTrue: [ ^ true ].

	aBuilder oldClass class class = TraitedMetaclass ifTrue: [ ^ true ].
	aBuilder superclass class class = TraitedMetaclass ifTrue: [ ^ true ].

	aBuilder traitComposition asTraitComposition isEmpty ifFalse: [ ^ true ].
	aBuilder classTraitComposition asTraitComposition isEmpty ifFalse: [ ^ true ].

	^ false
]

{ #category : 'reading' }
TraitBuilderEnhancer class >> readClassSideOf: aClass into: aDefinition [
	"We use #basicTraitComposition and not #traitComposition because #traitComposition adds TraitedClass to the trait composition and we do not have it in the definition"

	aDefinition classTraitComposition: aClass class basicTraitComposition
]

{ #category : 'reading' }
TraitBuilderEnhancer class >> readInstanceSideOf: aClass into: aDefinition [

	aDefinition traitComposition: aClass traitComposition
]

{ #category : 'modifying in place' }
TraitBuilderEnhancer class >> reinstallMethodsAddedTo: aBehavior [
	"The trait composition installs the methods of the traits"

	(aBehavior classSide class includesBehavior: TraitedMetaclass) ifTrue: [ aBehavior rebuildMethodDictionary ]
]

{ #category : 'class modifications' }
TraitBuilderEnhancer class >> replaceClasses: aDictionary in: aDefinition [
	"The trait compositions use the new version of the traits that a modification rebuilds"

	aDefinition
		traitComposition: (aDefinition traitComposition copyReplacingTraits: aDictionary);
		classTraitComposition: (aDefinition classTraitComposition copyReplacingTraits: aDictionary)
]

{ #category : 'class modifications' }
TraitBuilderEnhancer >> afterInstallingClass: aClassChange [
	"The class is a user of its traits, and of TraitedClass when its metaclass is traited. When it replaces an old class, the become made it a user of the traits of the old class: it stops being one first"

	| newClass newMetaclass |
	newClass := aClassChange newClass.
	newMetaclass := aClassChange newMetaclass.
	aClassChange oldDefinition ifNotNil: [ :oldDefinition |
		oldDefinition traitComposition removeUser: newClass.
		oldDefinition classTraitComposition removeUser: newMetaclass.
		TraitedClass removeUser: newMetaclass ].
	(self isTraitedMetaclass: builder) ifFalse: [ ^ self ].
	newClass traitComposition addUser: newClass.
	newMetaclass traitComposition addUser: newMetaclass.
	TraitedClass addUser: newMetaclass
]

{ #category : 'class modifications' }
TraitBuilderEnhancer >> afterMethodsCompiled: aBuilder [
	"we need to remove the categories leftover after removing Traits"

	aBuilder newClass removeNonexistentSelectorsFromProtocols.
	aBuilder newClass class removeNonexistentSelectorsFromProtocols.

	(self isTraitedMetaclass: aBuilder) ifFalse: [ ^ self ].

	builder newMetaclass rebuildMethodDictionary.
	aBuilder newClass rebuildMethodDictionary
]

{ #category : 'accessing' }
TraitBuilderEnhancer >> allSlotsForBuilder: aBuilder [

	| resultingSlots |
	resultingSlots := (super allSlotsForBuilder: aBuilder) asOrderedCollection.

	"We reject the slots that already have a slot in the class or a superclass"
	aBuilder traitComposition asTraitComposition slotsCopy do: [ :slot |
		(resultingSlots anySatisfy: [ :slot2 | slot name = slot2 name ]) ifFalse: [ resultingSlots add: slot ] ].

	^ resultingSlots
]

{ #category : 'accessing' }
TraitBuilderEnhancer >> allSlotsToInstallForBuilder: aBuilder [

	| resultingSlots |
	resultingSlots := self
		                  eliminateDuplicates: aBuilder slots , aBuilder traitComposition asTraitComposition slotsCopy
		                  withSuperclassSlots: (aBuilder superclass
				                   ifNil: [ #(  ) ]
				                   ifNotNil: [ :x | x allSlots ]).

	^ resultingSlots
]

{ #category : 'class modifications' }
TraitBuilderEnhancer >> beforeReplacingClass: aClassChange [
	"A new version of a trait keeps the users of the trait it replaces"

	aClassChange newClass isTrait ifFalse: [ ^ self ].
	aClassChange newClass users: aClassChange oldClass users.
	aClassChange newMetaclass users: aClassChange oldMetaclass users
]

{ #category : 'events' }
TraitBuilderEnhancer >> classCreated: aBuilder [

	(self isTraitedMetaclass: aBuilder) ifFalse: [ ^ self ].

	builder newMetaclass initializeBasicMethods.

	builder newClass traitComposition: self traitComposition.
	builder newMetaclass traitComposition: self classTraitComposition
]

{ #category : 'accessing' }
TraitBuilderEnhancer >> classTraitComposition [
	^ builder classTraitComposition asTraitComposition
]

{ #category : 'accessing' }
TraitBuilderEnhancer >> classTraitCompositionOf: aBuilder [

	^ aBuilder classTraitComposition asTraitComposition
]

{ #category : 'utilities' }
TraitBuilderEnhancer >> classTraitCompositionOfClass: aClass [
	"We are using #basicTraitComposition and not #traitCompostion because #traitComposition adds TraitedClass to the trait composition and we do not have it in the builder's trait."

	^ aClass class basicTraitComposition asTraitComposition
]

{ #category : 'class modifications' }
TraitBuilderEnhancer >> configureClass: newClass superclass: superclass withLayoutType: layoutType slots: slots [
	| resultingSlots |
	self validateTraitComposition: self traitComposition ofClass: builder oldClass.

	resultingSlots := self allSlotsToInstallForBuilder: builder.

	newClass superclass: superclass withLayoutType: layoutType slots: resultingSlots
]

{ #category : 'class modifications' }
TraitBuilderEnhancer >> configureMetaclass: newMetaclass superclass: superclass withLayoutType: aLayoutType slots: classSlots [
	| resultingSlots |
	self validateTraitComposition: self classTraitComposition ofClass: builder oldMetaclass.

	resultingSlots := self
		eliminateDuplicates: classSlots , self classTraitComposition slotsCopy
		withSuperclassSlots: superclass allSlots.

	newMetaclass superclass: superclass withLayoutType: aLayoutType slots: resultingSlots
]

{ #category : 'utilities' }
TraitBuilderEnhancer >> eliminateDuplicates: aSlotCollection withSuperclassSlots: superclassSlots [
	| resultingSlots |
	resultingSlots := OrderedCollection new.

	aSlotCollection
		do: [ :e |
			((resultingSlots noneSatisfy: [ :x | e name = x name ]) and: [ superclassSlots noneSatisfy: [ :x | e name = x name ] ])
				ifTrue: [ resultingSlots add: e ] ].


	^ resultingSlots asArray
]

{ #category : 'initialization' }
TraitBuilderEnhancer >> initialize [
	"shouldUpdateSubclassesMethodDictionaries is not used anymore: a class modification rebuilds the subclasses of a class that stops using traits. It stays until the next release, so that loading this version does not remove a slot from a builder enhancer while it runs"

	<ignoreUnusedVariables: #( #shouldUpdateSubclassesMethodDictionaries )>
	super initialize
]

{ #category : 'initialization' }
TraitBuilderEnhancer >> initializeBuilder: aBuilder [
	super initializeBuilder: aBuilder.

	builder := aBuilder.

	aBuilder addChangeComparer: TraitCompositionChangedDetector
]

{ #category : 'testing' }
TraitBuilderEnhancer >> isTraitedMetaclass: aBuilder [

	^ aBuilder metaclassClass includesBehavior: TraitedMetaclass
]

{ #category : 'accessing' }
TraitBuilderEnhancer >> metaclassClassFor: aBuilder [

	aBuilder metaSuperclass = Trait ifTrue: [ ^ MetaclassForTraits ].

	(aBuilder traitComposition asTraitComposition isNotEmpty or: [
		 aBuilder classTraitComposition asTraitComposition isNotEmpty or: [ aBuilder superclass class class = TraitedMetaclass ] ]) ifTrue: [ ^ TraitedMetaclass ].

	^ super metaclassClassFor: aBuilder
]

{ #category : 'events' }
TraitBuilderEnhancer >> migrateInstancesTo: aClass installer: aShiftClassInstaller [

	"Traits does not have instances"
	aClass isTrait
		ifTrue: [ ^ self ].

	super migrateInstancesTo: aClass installer: aShiftClassInstaller
]

{ #category : 'class modifications' }
TraitBuilderEnhancer >> migratesInstancesOf: aClassChange [
	"A trait has no instances"

	^ aClassChange oldClass isTrait not
]

{ #category : 'class modifications' }
TraitBuilderEnhancer >> propagateChangesToRelatedClasses: newClass builder: aBuilder [

	super propagateChangesToRelatedClasses: newClass builder: aBuilder.

	"If the newClass is a trait I have to remake the users of it"
	newClass isTrait ifFalse: [ ^ self ].
	(builder changes noneSatisfy: [ :each | each hasChangeClassSideShape or: [ each hasChangeInstanceSideShape ] ]) ifTrue: [ ^ self ].

	newClass users do: [ :user | user classInstaller remake: user basedOn: aBuilder ]
]

{ #category : 'accessing' }
TraitBuilderEnhancer >> traitComposition [
	^ builder traitComposition asTraitComposition
]

{ #category : 'accessing' }
TraitBuilderEnhancer >> traitCompositionOf: aBuilder [

	^ aBuilder traitComposition asTraitComposition
]

{ #category : 'utilities' }
TraitBuilderEnhancer >> traitCompositionOfClass: aClass [

	^ aClass traitComposition asTraitComposition
]

{ #category : 'migrating' }
TraitBuilderEnhancer >> validateRedefinition: anOldClass [
	(anOldClass isNotNil and: [ anOldClass isTrait ~= builder isTrait ])
		ifTrue: [ self error: 'A class should not be redefined as a trait. First remove it from the system.' ]
]

{ #category : 'validating' }
TraitBuilderEnhancer >> validateTraitComposition: aTraitComposition ofClass: aClass [

	^ (aTraitComposition allTraits includes: aClass) ifTrue: [ self error: 'Cyclic Trait composition' ]
]
