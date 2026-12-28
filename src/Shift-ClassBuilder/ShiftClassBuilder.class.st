"
I know how to create classes in the system.
The classes are nor installed or modifies other objects. That is part of the job of the ShiftClassInstaller.

I can be extended by using a different builder enhancer. 
See ShDefaultBuilderEnhancer for a default implementation. 

I can be used directly to create anonymous classes, but it is better if you use the anonymous class installer.

I also can compare the old class with the configured new class to calculate the required changes.

I'm responsible to build class expressed with the fluid syntax.

```st
Object << #Point 
	slots: { #x . #y };
	tag: 'Basics';
	package: 'Kernel'
```	
	
### Design decisions

The KEY design decisions are:
- The code snippet above should be able to be used for scripting (interactively).
- The code snippet above must return a class builder 
- A class builder should offer two important messsage: 
-- `build` that returns a class but does not install it. 
-- `install` that installs the class in the system.

I keep what I build in a `ShClassDefinition`: my accessors change it. To modify an existing class, `ShiftClassBuilder>>#fillFor:` reads its whole definition with `ShClassDefinition class>>#fromClass:`. `ShiftClassSideBuilder` reads the instance side of the class with `ShClassDefinition>>#readInstanceSideFrom:`, to keep it when only the class side changes.

In the future we would like to revisit the need for such fluid class builders and also revisit the API of the class builder.There are too many conversion and we should realigned the APIs with the class default values too. 
"
Class {
	#name : 'ShiftClassBuilder',
	#superclass : 'Object',
	#instVars : [
		'newMetaclass',
		'newClass',
		'oldClass',
		'oldMetaclass',
		'builderEnhancer',
		'changeComparers',
		'changes',
		'superclassResolver',
		'inRemake',
		'sourcesManager',
		'definition'
	],
	#classVars : [
		'BuilderEnhancer'
	],
	#category : 'Shift-ClassBuilder-Builder',
	#package : 'Shift-ClassBuilder',
	#tag : 'Builder'
}

{ #category : 'defaults' }
ShiftClassBuilder class >> defaultBuildEnhancer [
	^ BuilderEnhancer ifNil: [ ShDefaultBuilderEnhancer ]
]

{ #category : 'accessing' }
ShiftClassBuilder class >> setDefaultBuilderEnhancer: aClass [
	BuilderEnhancer := aClass
]

{ #category : 'changes' }
ShiftClassBuilder >> addChange: aChange [
	changes add: aChange
]

{ #category : 'changes' }
ShiftClassBuilder >> addChangeComparer: aChangeComparer [
	changeComparers add: aChangeComparer
]

{ #category : 'accessing' }
ShiftClassBuilder >> allSlots [

	^ self builderEnhancer allSlotsForBuilder: self
]

{ #category : 'building' }
ShiftClassBuilder >> beExtension [

	self
		superclass: nil;
		metaSuperclass: Extension
]

{ #category : 'building' }
ShiftClassBuilder >> build [

	self prepareToBuild.
	^ self buildPrepared
]

{ #category : 'accessing' }
ShiftClassBuilder >> buildEnvironment [
	^ self definition buildEnvironment
]

{ #category : 'accessing' }
ShiftClassBuilder >> buildEnvironment: anObject [
	self definition buildEnvironment: anObject
]

{ #category : 'building' }
ShiftClassBuilder >> buildPrepared [
	"Build the class once I am prepared (#prepareToBuild): the installer prepares me to know whether I build a new class"

	"If this is the first build, when building a class.
	We need to check if there is no conflicts with existing subclasses.
	If we are in a remake, it have been done when building the superclass modified before."

	self isInRemake ifFalse: [ self validateSlotsOfSubclasses ].

	self createClasses.

	self oldClass ifNotNil: [ :old |
		"I do not like this check. We do it because #duplicateClassWithNewName: is using the builder to make a new class but defining an old class that does nto have the same name to copy all methods.
			This seems bad to me because them we do not announce any method creation while we create methods."
		old name = newClass name ifTrue: [ newClass basicTag: old packageTag ].
		self builderEnhancer compileMethodsFor: self ].

	self builderEnhancer afterMethodsCompiled: self.

	^ newClass
]

{ #category : 'accessing' }
ShiftClassBuilder >> builderEnhancer [
	^ builderEnhancer ifNil: [ self detectBuilderEnhancer ]
]

{ #category : 'accessing' }
ShiftClassBuilder >> changeComparers [
	^ changeComparers
]

{ #category : 'accessing' }
ShiftClassBuilder >> changes [
	^ changes
]

{ #category : 'accessing' }
ShiftClassBuilder >> classNamed: aName [

	^ self buildEnvironment at: aName ifAbsent: [ nil ]
]

{ #category : 'accessing' }
ShiftClassBuilder >> classSlots [
	^ self definition classSlots
]

{ #category : 'accessing' }
ShiftClassBuilder >> classSlots: aSlotCollection [
	self definition classSlots: aSlotCollection
]

{ #category : 'accessing' }
ShiftClassBuilder >> comment [
	^ self definition comment
]

{ #category : 'accessing' }
ShiftClassBuilder >> comment: anObject [
	self definition comment: anObject
]

{ #category : 'accessing - comment' }
ShiftClassBuilder >> comment:aComment stamp: anStamp [
	self comment: aComment.
	self commentStamp: anStamp
]

{ #category : 'accessing' }
ShiftClassBuilder >> commentStamp [
	^ self definition commentStamp
]

{ #category : 'accessing' }
ShiftClassBuilder >> commentStamp: anObject [
	self definition commentStamp: anObject
]

{ #category : 'changes' }
ShiftClassBuilder >> compareWithOldClass [
	"Comparing changes only needs to be done when updating (rebuilding) and existing class"
	self isRebuild ifFalse: [ ^ self ].
	
	changeComparers do: [ :e | e compareClass: oldClass with: self ].
	changes isEmpty ifTrue: [ ShNoChangesInClass signal ]
]

{ #category : 'compiling' }
ShiftClassBuilder >> compileMethods [

	self compileMethodsWith: (ShMethodRecompiler from: self oldClass to: newClass)
]

{ #category : 'compiling' }
ShiftClassBuilder >> compileMethodsWith: aMethodRecompiler [
	"Give the new class the methods of the old class, copied or compiled again by aMethodRecompiler"

	aMethodRecompiler recompile.
	newClass removeNonexistentSelectorsFromProtocols
]

{ #category : 'building' }
ShiftClassBuilder >> copyProtocol: aProtocol for: aBehavior [

	^ (Protocol named: aProtocol name class: aBehavior)
		  methodSelectors: aProtocol methodSelectors copy;
		  yourself
]

{ #category : 'building' }
ShiftClassBuilder >> copyProtocols [
	"The new class gets its own protocols: building it must not change the ones of the old class, whose methods are still to copy"

	newClass protocols: (oldClass protocols collect: [ :protocol | self copyProtocol: protocol for: newClass ]).
	newClass class protocols: (oldClass class protocols collect: [ :protocol | self copyProtocol: protocol for: newClass class ])
]

{ #category : 'installing' }
ShiftClassBuilder >> createClass [

	newClass := newMetaclass new.
	newClass setName: self name.

	self builderEnhancer
		configureClass: newClass
		superclass: self superclass
		withLayoutType: self layoutClass
		slots: (self withAdditionalSlots: self slots).

	newClass environment: self installingEnvironment.
	
	"Since Traits might add some methods in #classCreated:, we need to copy the protocols before we add them."
	self oldClass ifNotNil: [
		"Initialize the method dictionary at the right size to avoid growing it later."
		newClass methodDict: (MethodDictionary new: oldClass methodDict size). 
		self copyProtocols.
		self newClass commentSourcePointer: self oldClass commentSourcePointer ].

	self builderEnhancer classCreated: self
]

{ #category : 'building' }
ShiftClassBuilder >> createClasses [
	"Create the new class and its metaclass, without their methods"

	self createMetaclass.
	self createClass.
	self createSharedVariables.
	self installSlotsAndVariables
]

{ #category : 'building' }
ShiftClassBuilder >> createMetaclass [

	newMetaclass := self metaclassClass new.

	self builderEnhancer
		configureMetaclass: newMetaclass
		superclass: self metaSuperclass
		withLayoutType: FixedLayout
		slots: (self withAdditionalSlots: self classSlots)
]

{ #category : 'building' }
ShiftClassBuilder >> createSharedVariables [

	self builderEnhancer on: newClass declareClassVariables: self sharedVariables sharing: self sharedPools
]

{ #category : 'accessing' }
ShiftClassBuilder >> definition [
	"The definition of the class I build. My fluid messages (name:, slots:, package:...) fill it. A builder that existed before builders had a definition, kept by a refactoring change for example, gets an empty one"

	^ definition ifNil: [ definition := ShClassDefinition new ]
]

{ #category : 'accessing' }
ShiftClassBuilder >> definition: aDefinition [
	"Build aDefinition. I take a copy: building does not change the definition of the caller"

	definition := aDefinition copy.
	builderEnhancer := nil
]

{ #category : 'initialization' }
ShiftClassBuilder >> detectBuilderEnhancer [
	"The enhancer that applies to my definition, the most specific one when an enhancer and its subclasses apply, the default one when none applies. Several unrelated enhancers that apply are an error: none of them knows how to build what the others add"

	| applicableEnhancerClasses builderEnhancerClass |

	applicableEnhancerClasses := ShDefaultBuilderEnhancer allSubclasses select: [ :e | e isApplicableFor: self ].
	"A subclass of an applicable enhancer specializes it: it is used instead"
	applicableEnhancerClasses := applicableEnhancerClasses reject: [ :enhancerClass | applicableEnhancerClasses anySatisfy: [ :another | another inheritsFrom: enhancerClass ] ].
	applicableEnhancerClasses size > 1 ifTrue: [
		^ self error: ('Several builder enhancers apply to {1}: {2}' format: {
				   self name printString.
				   (applicableEnhancerClasses collect: [ :enhancerClass | enhancerClass name ] as: Array) printString }) ].
	builderEnhancerClass := applicableEnhancerClasses ifEmpty: [ self class defaultBuildEnhancer ] ifNotEmpty: [ applicableEnhancerClasses first ].
	builderEnhancer := builderEnhancerClass new.

	builderEnhancer initializeBuilder: self.
	^ builderEnhancer
]

{ #category : 'accessing' }
ShiftClassBuilder >> environment [

	^ self buildEnvironment
]

{ #category : 'accessing' }
ShiftClassBuilder >> environment: anObject [

	^ self buildEnvironment: anObject
]

{ #category : 'accessing' }
ShiftClassBuilder >> extendedClass [

	^ self definition extendedClass
]

{ #category : 'accessing' }
ShiftClassBuilder >> extendedClass: aClass [

	self definition extendedClass: aClass
]

{ #category : 'copying' }
ShiftClassBuilder >> fillClassSideFromEnvironment: anEnvironment [
	"The fluid definition of the instance side does not say the class slots: the class keeps the ones of the class of my name in anEnvironment"

	| old |
	old := anEnvironment at: self name ifAbsent: [ ^ self ].

	self classSlots: (ShClassDefinition fromClass: old) classSlots
]

{ #category : 'initialization' }
ShiftClassBuilder >> fillFor: aClass [
	"Read the definition of aClass, to rebuild it. Its name is validated as a new one, so that rebuilding a class known to the virtual machine warns. The environment where I look up classes stays mine"

	definition := (ShClassDefinition fromClass: aClass)
		              buildEnvironment: self buildEnvironment;
		              yourself.
	self name: self definition name.
	self oldClass: aClass.
	self detectBuilderEnhancer
]

{ #category : 'copying' }
ShiftClassBuilder >> fillInstanceSideFromClass: aClass [

	<reflection: 'Class structural modification - Fluid Builder class creation'>
	self definition readInstanceSideFrom: aClass.
	builderEnhancer := nil
]

{ #category : 'building' }
ShiftClassBuilder >> fluidInstall [
	"Install the class in the system environment, method #fluidInstall is implemented in behavior, too"

	^ self install
]

{ #category : 'testing' }
ShiftClassBuilder >> hasToMigrateInstances [
	^ self changes anySatisfy: [ :e | e hasToMigrateInstances ]
]

{ #category : 'initialization' }
ShiftClassBuilder >> initialize [

	super initialize.

	self useStrictSuperclass.

	definition := ShClassDefinition new.

	changeComparers := OrderedCollection new.
	changes := Set new.

	inRemake := false
]

{ #category : 'actions' }
ShiftClassBuilder >> install [
	"Install the class in the system environment"

	^ ShiftClassInstaller new makeWithBuilder: self
]

{ #category : 'compiling' }
ShiftClassBuilder >> installMethodsWith: aMethodRecompiler [
	"Give the new class, which replaces the old class, the methods of the old class, copied or compiled again by aMethodRecompiler, then the methods that the builder enhancer adds"

	newClass basicTag: oldClass packageTag.
	self compileMethodsWith: aMethodRecompiler.
	self builderEnhancer afterMethodsCompiled: self
]

{ #category : 'building' }
ShiftClassBuilder >> installSlotsAndVariables [
	"notify all the variables so they can react to being installed in a class"
	newClass classLayout slots do: [ :each | each installingIn: newClass ].
	newClass class classLayout slots do: [ :each | each installingIn: newClass class ].
	newClass classVariables do: [ :each | each installingIn: newClass ]
]

{ #category : 'accessing' }
ShiftClassBuilder >> installingEnvironment [
	"The build environment is used to find the classes used during the building of a class such as the layouts, and the installing environment is the environment in which the class should be installed."

	^ self definition installingEnvironment
]

{ #category : 'accessing' }
ShiftClassBuilder >> installingEnvironment: anObject [

	self definition installingEnvironment: anObject
]

{ #category : 'testing' }
ShiftClassBuilder >> instancesHasShrinked [
	
	^ self changes anySatisfy: [ :e | e instancesHasShrinked ]
]

{ #category : 'testing' }
ShiftClassBuilder >> isExtension [
	^ self metaSuperclass isKindOf: Extension class
]

{ #category : 'testing' }
ShiftClassBuilder >> isInRemake [

	"If the builder is in remake (when propagating changes to subclasses)"

	^ inRemake
]

{ #category : 'testing' }
ShiftClassBuilder >> isRebuild [
	"Are we rebuilding an existing class?"
	oldClass ifNil: [ ^false ].
	oldClass isAnonymous ifTrue: [ ^true ].
	^self name = oldClass name
]

{ #category : 'accessing' }
ShiftClassBuilder >> layout: aLayoutClass [
	"Added while merging FluidClassBuilder API and ShiftClassBuilder. Maybe we should deprecate #layoutClass:"

	^ self layoutClass: aLayoutClass
]

{ #category : 'accessing' }
ShiftClassBuilder >> layoutClass [

	^ self definition layoutClass
]

{ #category : 'accessing' }
ShiftClassBuilder >> layoutClass: aLayoutClass [
	self definition layoutClass: aLayoutClass
]

{ #category : 'accessing' }
ShiftClassBuilder >> markIsInRemake [
	inRemake := true
]

{ #category : 'accessing' }
ShiftClassBuilder >> metaSuperclass [

	^ self definition metaSuperclass
]

{ #category : 'accessing' }
ShiftClassBuilder >> metaSuperclass: aClass [

	self definition metaSuperclass: aClass
]

{ #category : 'accessing' }
ShiftClassBuilder >> metaclassClass [
	"The metaclass class is determined by the builder enhancer. In case you want to play with your own metaclass class, you can implement a subclass of the buildre enhancer and use this one overriding the method #metaclassClassFor:."

	^ self builderEnhancer metaclassClassFor: self
]

{ #category : 'accessing' }
ShiftClassBuilder >> name [
	^ self definition name
]

{ #category : 'accessing' }
ShiftClassBuilder >> name: anObject [
	self definition name: anObject
]

{ #category : 'accessing' }
ShiftClassBuilder >> newClass [
	^ newClass
]

{ #category : 'accessing' }
ShiftClassBuilder >> newMetaclass [
	^ newMetaclass
]

{ #category : 'changes' }
ShiftClassBuilder >> notifyChanges [
	changes do: #announceChanges
]

{ #category : 'accessing' }
ShiftClassBuilder >> oldClass [
	^ oldClass
]

{ #category : 'accessing' }
ShiftClassBuilder >> oldClass: anObject [
	oldClass := anObject.
	oldClass ifNotNil: [oldMetaclass := oldClass class]
]

{ #category : 'accessing' }
ShiftClassBuilder >> oldMetaclass [
	^ oldMetaclass
]

{ #category : 'accessing' }
ShiftClassBuilder >> package [

	^ self definition package
]

{ #category : 'accessing' }
ShiftClassBuilder >> package: aString [

	self definition package: aString
]

{ #category : 'building' }
ShiftClassBuilder >> prepareToBuild [
	"Find the class I replace, the enhancer that applies to my definition, and validate it"

	self tryToFillOldClass.
	self detectBuilderEnhancer.
	self builderEnhancer validateRedefinition: self oldClass.
	self validateSuperclass
]

{ #category : 'private' }
ShiftClassBuilder >> privateSlots: aCollection [
	self definition slots: aCollection
]

{ #category : 'changes' }
ShiftClassBuilder >> propagateChangesTo: anotherBuilder [
	changes do: [ :e | e propagateToSubclasses: anotherBuilder ]
]

{ #category : 'accessing' }
ShiftClassBuilder >> sharedPools [
	^ self definition sharedPools
]

{ #category : 'accessing' }
ShiftClassBuilder >> sharedPools: aCollectionOrString [
	"The paramter can be either a collection of symbols or a string that should be converted into a collection of symbols, or a Class where we get the name"

	self definition sharedPools: aCollectionOrString
]

{ #category : 'accessing' }
ShiftClassBuilder >> sharedPoolsFromString: aCollectionOrString [
	"This should be only used for old style class defs"

	self definition sharedPools: aCollectionOrString
]

{ #category : 'accessing' }
ShiftClassBuilder >> sharedVariables [
	^ self definition classVariables
]

{ #category : 'accessing' }
ShiftClassBuilder >> sharedVariables: aCollection [
	self definition classVariables: aCollection
]

{ #category : 'accessing' }
ShiftClassBuilder >> sharedVariablesFromString: aString [
	"Note: this method should not be used outside of old style class definitions"
	self definition classVariables: aString asClassVariableCollection
]

{ #category : 'accessing' }
ShiftClassBuilder >> slots [
	^ self definition slots
]

{ #category : 'accessing' }
ShiftClassBuilder >> slots: aCollection [

	self privateSlots: aCollection
]

{ #category : 'accessing' }
ShiftClassBuilder >> slotsFromString: aString [
	"Note: this method should not be used outside of old style class definitions"
	self slots: aString asSlotCollection
]

{ #category : 'accessing' }
ShiftClassBuilder >> sourcesManager [
	^ sourcesManager
]

{ #category : 'accessing' }
ShiftClassBuilder >> sourcesManager: aNoSourcesManager [ 
	
	sourcesManager := aNoSourcesManager 
]

{ #category : 'accessing' }
ShiftClassBuilder >> superclass [

	^ self definition superclass
]

{ #category : 'accessing' }
ShiftClassBuilder >> superclass: aSuperclass [

	self definition superclass: aSuperclass
]

{ #category : 'accessing' }
ShiftClassBuilder >> superclassBinding [
	"The global the definition names the superclass by, or nil when the definition gives only the superclass (see #superclassBinding:)"

	^ self definition superclassBinding
]

{ #category : 'accessing' }
ShiftClassBuilder >> superclassBinding: aBinding [
	"aBinding is the global the definition names the superclass by, as a method keeps the globals it reads in its literals. When it is a deprecated alias of the superclass, the class I build keeps it (see ShiftClassInstaller>>#recordSuperclassBindingIn:)"

	self definition superclassBinding: aBinding
]

{ #category : 'accessing' }
ShiftClassBuilder >> superclassName [
	^ self definition superclassName
]

{ #category : 'accessing' }
ShiftClassBuilder >> superclassName: anObject [

	self definition superclassName: anObject
]

{ #category : 'accessing' }
ShiftClassBuilder >> superclassResolver: asuperclassResolver [
	superclassResolver:= asuperclassResolver
]

{ #category : 'accessing' }
ShiftClassBuilder >> tag [

	^ self definition tag
]

{ #category : 'accessing' }
ShiftClassBuilder >> tag: anObject [

	self definition tag: anObject
]

{ #category : 'building' }
ShiftClassBuilder >> tryToFillOldClass [

	oldClass ifNotNil: [ ^ self ].
	self name ifNil: [ ^ self ].
	self oldClass: (self installingEnvironment at: self name ifAbsent: [ nil ])
]

{ #category : 'building' }
ShiftClassBuilder >> useStrictSuperclass [
	"default behavior"
	"If I am use, the superResolver will resolve unknown superclass by raising an error"
	self superclassResolver: ClassResolverStrictResolve new
]

{ #category : 'private' }
ShiftClassBuilder >> validateSlotsOfSubclasses [
	"The subclasses of the class I replace must not define a slot that my slots or the slots of my superclass now define"

	| slotNames classSlotNames superclassSlots superclassClassSlots |
	oldClass ifNil: [ ^ self ].

	superclassSlots := #(  ).
	superclassClassSlots := #(  ).
	self superclass ifNotNil: [ :aSuperclass |
		superclassSlots := aSuperclass allSlots.
		superclassClassSlots := aSuperclass class allSlots ].

	slotNames := superclassSlots , self slots collect: [ :slot | slot name ].
	classSlotNames := superclassClassSlots , self classSlots collect: [ :slot | slot name ].

	oldClass allSubclassesDo: [ :aSubclass |
		aSubclass slots do: [ :anotherSlot |
			(slotNames includes: anotherSlot name) ifTrue: [
				DuplicatedSlotName new
					oldSlot: anotherSlot;
					newSlot: nil;
					host: aSubclass;
					signal ] ] ].

	oldClass allSubclassesDo: [ :aSubclass |
		aSubclass class slots do: [ :anotherSlot |
			(classSlotNames includes: anotherSlot name) ifTrue: [
				DuplicatedSlotName new
					oldSlot: anotherSlot;
					newSlot: nil;
					host: aSubclass class;
					signal ] ] ]
]

{ #category : 'private' }
ShiftClassBuilder >> validateSuperclass [
	self superclass ifNil: [ ^self ].
	oldClass ifNil: [ ^ self ].

	self superclass withAllSuperclassesDo: [ :aSuperclass |
		aSuperclass = oldClass ifTrue:[
			CircularHierarchyError signalFor: oldClass ]]
]

{ #category : 'private' }
ShiftClassBuilder >> withAdditionalSlots: aSlotCollection [
	"Some slots are relying on additional slots for internal behavior. This method adds them to the list of slots of the class."

	| slots |
	slots := aSlotCollection asOrderedCollection.

	aSlotCollection do: [ :slot | slot addAdditionalSlotsTo: slots ].

	^ slots asArray
]
