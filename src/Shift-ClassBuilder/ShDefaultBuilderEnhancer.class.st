"
I am notified of all the events and modifications performed by the ShiftClassBuilder.

I am the point of extension to add new features to it in a modular way.
Also I can configure the builder to add more comparers or do additional things.

One enhancer at most applies to a class: `ShiftClassBuilder>>#detectBuilderEnhancer` uses the subclass whose `isApplicableFor:` answers true, the most specific one when a subclass of it applies too, and me when none does. It signals an error when unrelated enhancers apply, because none of them knows how to build what the others add.

A package that adds data to a class definition, such as Traits, reads it from an existing class in my class side `readInstanceSideOf:into:` and `readClassSideOf:into:`. See `ShClassDefinition`.

A class modification (`ShClassModification`) rebuilds the classes whose definition refers to the class it modifies: the enhancers say which, besides the subclasses, in my class side `classesReferringTo:`, and make the data they add to a definition refer to the new classes in `replaceClasses:in:`. In the commit, `beforeReplacingClass:` and `afterInstallingClass:` let the enhancer of a class update what refers to it outside of its definition, such as the users of a trait. `migratesInstancesOf:` answers false for classes without instances, such as traits.
"
Class {
	#name : 'ShDefaultBuilderEnhancer',
	#superclass : 'Object',
	#category : 'Shift-ClassBuilder-Builder',
	#package : 'Shift-ClassBuilder',
	#tag : 'Builder'
}

{ #category : 'class modifications' }
ShDefaultBuilderEnhancer class >> classesReferringTo: aClass [
	"Answer the classes, other than its subclasses, whose definition refers to aClass with the data that I add to class definitions: a modification that rebuilds aClass rebuilds them too. I add no data"

	^ #(  )
]

{ #category : 'testing' }
ShDefaultBuilderEnhancer class >> isApplicableFor: aBuilder [
	^ false
]

{ #category : 'reading' }
ShDefaultBuilderEnhancer class >> readClassSideOf: aClass into: aDefinition [
	"Read from aClass the class-side data that I add to a class definition. See #readInstanceSideOf:into:. I add no data"
]

{ #category : 'reading' }
ShDefaultBuilderEnhancer class >> readInstanceSideOf: aClass into: aDefinition [
	"Read from aClass the instance-side data that I add to a class definition, and store it in aDefinition with ShClassDefinition>>#extensionAt:put:. Every enhancer reads its data, whether it applies to aClass or not, so that the definition of a class is complete. I add no data"
]

{ #category : 'modifying in place' }
ShDefaultBuilderEnhancer class >> reinstallMethodsAddedTo: aBehavior [
	"aBehavior, a class or a metaclass, was modified in place, and names used by its methods now resolve to other variables. Install again the methods that I add to aBehavior, as when the class is built, so that they stay mine. The installer recompiles the methods that aBehavior defines. I add no method"
]

{ #category : 'class modifications' }
ShDefaultBuilderEnhancer class >> replaceClasses: aDictionary in: aDefinition [
	"Make the data that I add to aDefinition refer to the replacement of the classes that aDictionary maps, when a class modification replaces them. Every enhancer replaces its data, whether it applies to aDefinition or not. I add no data"

	
]

{ #category : 'class modifications' }
ShDefaultBuilderEnhancer >> afterInstallingClass: aClassChange [
	"Called once the new class of aClassChange is installed: new, or in place of the old class in the commit of a class modification. Update what refers to the class outside of it. The old class is gone: aClassChange oldDefinition says what it was. In a modification I am called in the critical section, by a process of the highest priority that acts on behalf of the caller: do not wait. An error does not stop the modification: it is signalled at its end. A warning does the same, also when the caller resumes the warnings, as a load does: the handlers of the caller do not see it"

	
]

{ #category : 'class modifications' }
ShDefaultBuilderEnhancer >> afterMethodsCompiled: builder [
]

{ #category : 'migrating' }
ShDefaultBuilderEnhancer >> afterMigratingClass: aBuilder installer: anInstaller [
	"The class installer sends me with #afterInstallingClass:, which replaces me, for the enhancers that define me. As there, a caller that resumes the warnings does not see a warning signalled by an enhancer. I will be removed in Pharo 16"
]

{ #category : 'accessing' }
ShDefaultBuilderEnhancer >> allSlotsForBuilder: aBuilder [

	^ aBuilder definition allSlots
]

{ #category : 'accessing' }
ShDefaultBuilderEnhancer >> allSlotsToInstallForBuilder: aBuilder [

	^ aBuilder definition allSlots
]

{ #category : 'migrating' }
ShDefaultBuilderEnhancer >> beforeMigratingClass: aBuilder installer: anInstaller [
	"The class installer sends me with #beforeReplacingClass:, which replaces me, for the enhancers that define me. For a new class, it sends me alone. I will be removed in Pharo 16"
]

{ #category : 'class modifications' }
ShDefaultBuilderEnhancer >> beforeReplacingClass: aClassChange [
	"Called at each attempt to commit a class modification, in the process of the caller, before the critical section replaces the old class by the new one: give the new class or metaclass what the old one holds outside of its definition. Only the new objects may change: the modification can still stop, or call me again when the commit starts again"

	
]

{ #category : 'events' }
ShDefaultBuilderEnhancer >> classCreated: builder [
]

{ #category : 'class modifications' }
ShDefaultBuilderEnhancer >> compileMethodsFor: aBuilder [
	aBuilder compileMethods
]

{ #category : 'class modifications' }
ShDefaultBuilderEnhancer >> configureClass: newClass superclass: superclass withLayoutType: layoutType slots: slots [
	newClass superclass: superclass withLayoutType: layoutType slots: slots
]

{ #category : 'class modifications' }
ShDefaultBuilderEnhancer >> configureMetaclass: newMetaclass superclass: superclass withLayoutType: aLayoutType slots: classSlots [
	newMetaclass superclass: superclass withLayoutType: aLayoutType slots: classSlots
]

{ #category : 'migrating' }
ShDefaultBuilderEnhancer >> hasToSkipSlot: aSlot [
	^ Class hasSlotNamed: aSlot name
]

{ #category : 'initialization' }
ShDefaultBuilderEnhancer >> initializeBuilder: aBuilder [

	aBuilder addChangeComparer: ShSharedPoolChangeDetector.
	aBuilder addChangeComparer: ShSharedVariablesChangeDetector.
	aBuilder addChangeComparer: ShSlotChangeDetector.
	aBuilder addChangeComparer: ShLayoutChangeDetector.
	aBuilder addChangeComparer: ShBitLayoutChangeDetector.
	aBuilder addChangeComparer: ShClassSlotChangeDetector.
	aBuilder addChangeComparer: ShSuperclassChangeDetector.
	aBuilder addChangeComparer: ShMetaclassChangeDetector
]

{ #category : 'accessing' }
ShDefaultBuilderEnhancer >> metaclassClassFor: aBuilder [

	^ Metaclass
]

{ #category : 'events' }
ShDefaultBuilderEnhancer >> migrateInstancesTo: aClass installer: aShiftClassInstaller [

	aShiftClassInstaller migrateInstancesTo: aClass
]

{ #category : 'events' }
ShDefaultBuilderEnhancer >> migrateToClass: aClass installer: aShiftClassInstaller [

	aShiftClassInstaller migrateClassTo: aClass
]

{ #category : 'class modifications' }
ShDefaultBuilderEnhancer >> migratesInstancesOf: aClassChange [
	"Answer whether the instances of the old class of aClassChange migrate to the new class when their shape changes. An enhancer that builds classes without instances answers false"

	^ true
]

{ #category : 'class modifications' }
ShDefaultBuilderEnhancer >> on: newClass declareClassVariables: sharedVariables sharing: sharedPoolNames [
	newClass
		declareClassVariables: sharedVariables;
		sharingSharedPoolNames:sharedPoolNames
]

{ #category : 'class modifications' }
ShDefaultBuilderEnhancer >> propagateChangesToRelatedClasses: newClass builder: aBuilder [

	newClass subclasses do: [ :subclass | subclass classInstaller remake: subclass basedOn: aBuilder ]
]

{ #category : 'class modifications' }
ShDefaultBuilderEnhancer >> validateRedefinition: anOldClass [
	"Subclasses can validate that the new definition is coherent with the old class"
]
