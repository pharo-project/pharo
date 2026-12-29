"
I modify a class that already exists, with the classes that refer to it: its subclasses, and the classes that the builder enhancers add, such as the users of a trait. `ShiftClassInstaller>>#make` creates me when its builder replaces an existing class, and sends me `#apply`.

I work in three phases, so that the system is never left half modified:

1. Plan (`#plan:`), without side effect on the system. I build every new class and metaclass, a class after the classes it refers to, with its methods (`ShMethodRecompiler`), and I compare it with the old one (`ShClassChange`). A failure leaves the system as it was.
2. Commit (`#commit`). First the code that is not mine runs, in the process of the caller: the slots and the class variables whose definition changes copy their values (`#prepareValues`), and the builder enhancers complete the new classes. Then, in a critical section (`#critical:`), one `elementsForwardIdentityTo:` replaces the old classes, metaclasses, class variables and instances at once (`#replaceOldObjects`), and the builder enhancers update what refers to the classes, such as the users of a trait (`#completeReplacement`).
3. Finish (`#finish`), the system being consistent: sources, package, protocols, then the announcements, a class before the classes that refer to it, each class and metaclass once when it changed.

A class whose definition changes only its package, tag or comment is not rebuilt.

## Design Rationale

- The critical section runs in a process of the highest priority, while the process of the caller waits for it. Raising the priority of the caller would not do: when the debugger steps the modification, its code runs in the process of the debugger.
- The code of the slots runs in the process of the caller, out of the critical section: it can wait, signal an exception to the caller, or be debugged. Meanwhile, instances are created or change. The critical section gives them their copy first, on behalf of the process of the caller. When this code signals an exception, or when a class changed, the attempt stops before it replaced anything, and the commit starts again. The copies that are up to date stay. After a few attempts it gives up (`ShClassModificationInterruptedError`).
- The builder enhancers update what refers to the classes in the critical section too: nothing can terminate the modification between the become and them. The handlers of the caller are in another process: a notification runs its default action, any other exception, a warning included, stops the builder enhancer and is one of the errors signalled at the end.
- A failure after the become, of a builder enhancer or of a subscriber for example, does not stop the next steps: once all are done, a `ShClassModificationFinishError` holds the errors, each with a copy of its stack.
- Every subclass of a rebuilt class is rebuilt, even when nothing changes for it but its superclass: the copied methods make it cheap, and its instances migrate only when their shape changes.

## Invariants and Assumptions

- At the become, every instance of the old classes is in the collection that it replaces. The instances are collected after the last code that is not mine. From there to the become, no other process runs, as my code does not wait. And I create only arrays, blocks and the copies, as I can modify a class that I use, such as `WriteStream` (see `#replaceOldObjects`).
- An instance can be a proxy: I send it no message but `identityHash`, which must answer the one of the instance itself. The code of the slots can send others.
- The fields of the slots that do not change, and the class variables, are copied after the last code that is not mine: what this code writes in them is kept.
- An attempt that stops leaves the classes, the instances and the class variables as I found them. What the code of the slots does by itself stays, and it can run several times for an instance, when a field that it reads changed. Each time it gets another copy, and only the last one replaces the instance: a slot that registers in another object the copy that it writes can register one that is thrown away.
- To know whether an instance changed since its copy, I compare its fields. I do not see a value that a slot stores out of the instance: a virtual slot, or a slot that keeps the same holder in its field and writes in it, such as `ObservableSlot`, `WeakSlot`, `HistorySlot` and `ProcessLocalSlot`. When such a slot is virtual or its definition changes, a value that another process, or the code of a slot, writes between the copy of the instance and the critical section is lost.
- The commit checks that the classes did not change since the plan, by another process, by code that the plan ran or by the code of a slot: otherwise it stops before it replaces anything.
- Terminating the process in the plan, in the code of a slot or in the handler of an exception changes nothing. Once the classes are replaced, they are consistent, but some announcements are not sent. Only a builder enhancer that waits in the critical section can be interrupted: it must not.
- The superclasses of the metaclasses (`Object`, `Behavior`, `ClassDescription` and `Class`) cannot be modified: the plan refuses them.
- The pick up of an undeclared variable by a new class variable (`Class>>#basicDeclareClassVariable:`) happens in the plan: when the modification fails later, the undeclared variable stays bound to the class variable of the class not installed.
- The anonymous subclasses of a class, which their superclass does not know, are not rebuilt.
- A method or a block that is running on an old instance or class, in any process, the one of the modification included, goes on with its old code: it accesses the fields of the old layout, which can be other slots, or past the end of the object when the instances shrink.

## Variables

### Instance variables

- **installer** (`ShiftClassInstaller`): its builder defines the modification; it installs in the environment, writes the sources and announces.
- **changes** (`OrderedCollection` of `ShClassChange`): one per class rebuilt, a class after the classes it refers to. The first is the class of the builder.
- **replacedClasses** (`IdentityDictionary` of `Behavior` to `Behavior`): each old class and metaclass with its new version.
- **errors** (`OrderedCollection` of `Exception`): the errors of the steps after the become, signalled together at the end (`ShClassModificationFinishError`).
"
Class {
	#name : 'ShClassModification',
	#superclass : 'Object',
	#instVars : [
		'installer',
		'changes',
		'replacedClasses',
		'errors'
	],
	#category : 'Shift-ClassBuilder-Installer',
	#package : 'Shift-ClassBuilder',
	#tag : 'Installer'
}

{ #category : 'instance creation' }
ShClassModification class >> installer: aClassInstaller [
	"A modification of the class that the builder of aClassInstaller replaces"

	^ self new
		  installer: aClassInstaller;
		  yourself
]

{ #category : 'applying' }
ShClassModification >> apply [
	"Modify the class that the builder of the installer replaces, and answer the class installed. Plan the modification without changing the system, commit it at once, then tell the system"

	| oldClass oldDefinition |
	oldClass := self rootBuilder oldClass.
	oldDefinition := ShClassDefinition fromClass: oldClass.
	(self needsToRebuild: oldClass from: oldDefinition) ifFalse: [ ^ self updateMetadataOf: oldClass ].
	self plan: oldDefinition.
	self commit.
	self finish.
	^ self rootChange newClass
]

{ #category : 'committing' }
ShClassModification >> blocksOfShrinkingInstances [
	"The blocks created on instances that shrink run the code of the old class: they would read fields that are gone"

	| shrinkingClasses blocks |
	shrinkingClasses := self instanceMigrations select: [ :migration | migration shrinks ] thenCollect: [ :migration | migration oldClass ].
	shrinkingClasses ifEmpty: [ ^ #(  ) ].
	blocks := OrderedCollection new.
	FullBlockClosure allSubInstancesDo: [ :block | (shrinkingClasses includes: block receiver class) ifTrue: [ blocks add: block ] ].
	^ blocks
]

{ #category : 'planning' }
ShClassModification >> build: aChange [
	"Build the new class of aChange with its methods, the classes it refers to being built, and prepare its commit. Its builder is prepared (ShiftClassBuilder>>#prepareToBuild)"

	| builder |
	builder := aChange builder.
	builder createClasses.
	replacedClasses
		at: aChange oldClass put: aChange newClass;
		at: aChange oldMetaclass put: aChange newMetaclass.
	builder installMethodsWith: (ShMethodRecompiler from: aChange oldClass to: aChange newClass).
	aChange isAnonymous ifFalse: [ installer bindMethodsOf: aChange newClass ].
	"The pragmas of a class that is not installed must not be found. They are found again once the classes are replaced, see #finish"
	aChange newMetaclass methods do: [ :method | method uncachePragmas ].
	aChange compareClassesReplacing: replacedClasses.
	aChange prepareCommit.
	changes add: aChange
]

{ #category : 'planning' }
ShClassModification >> changeOf: anOldClass [
	"The change of a class that refers to a class rebuilt before it: a subclass, or a class that the builder enhancers add. Its definition stays, with the new version of the classes it refers to"

	| rootBuilder builder oldDefinition |
	rootBuilder := self rootBuilder.
	builder := ShiftClassBuilder new.
	builder
		buildEnvironment: rootBuilder buildEnvironment;
		fillFor: anOldClass;
		installingEnvironment: rootBuilder installingEnvironment.
	oldDefinition := builder definition copy.
	builder definition replaceClasses: replacedClasses.
	(self inheritsTheLayoutOfTheRoot: anOldClass) ifTrue: [ builder layoutClass: rootBuilder layoutClass ].
	builder prepareToBuild.
	^ ShClassChange builder: builder oldDefinition: oldDefinition
]

{ #category : 'accessing' }
ShClassModification >> changes [
	"The change of each class that the modification rebuilds, a class after the classes it refers to"

	^ changes
]

{ #category : 'planning' }
ShClassModification >> classesReferringTo: aClass [
	"The subclasses of aClass, and the classes that the builder enhancers add, such as the users of a trait"

	| classes |
	classes := IdentitySet withAll: aClass subclasses.
	ShDefaultBuilderEnhancer allSubclassesDo: [ :enhancerClass | classes addAll: (enhancerClass classesReferringTo: aClass) ].
	^ classes reject: [ :class | class isObsolete ]
]

{ #category : 'planning' }
ShClassModification >> classesToRebuildFrom: aClass [
	"Answer aClass and the classes whose definition refers to a class to rebuild, each after the classes it refers to, so that it is built with their new version"

	| referringClasses waitingCounts queue ordered |
	referringClasses := IdentityDictionary new.
	queue := OrderedCollection with: aClass.
	[ queue isEmpty ] whileFalse: [
		| class |
		class := queue removeFirst.
		(referringClasses includesKey: class) ifFalse: [
			| classes |
			classes := self classesReferringTo: class.
			referringClasses at: class put: classes.
			queue addAll: classes ] ].
	waitingCounts := IdentityDictionary new.
	referringClasses keysDo: [ :class | waitingCounts at: class put: 0 ].
	referringClasses do: [ :classes | classes do: [ :class | waitingCounts at: class put: (waitingCounts at: class) + 1 ] ].
	ordered := OrderedCollection new.
	queue := OrderedCollection with: aClass.
	[ queue isEmpty ] whileFalse: [
		| class |
		class := queue removeFirst.
		ordered add: class.
		(referringClasses at: class) do: [ :referringClass |
			| count |
			count := (waitingCounts at: referringClass) - 1.
			waitingCounts at: referringClass put: count.
			count = 0 ifTrue: [ queue add: referringClass ] ] ].
	ordered size = referringClasses size ifFalse: [ ^ self error: ('The classes to rebuild with {1} refer to each other' format: { aClass printString }) ].
	^ ordered
]

{ #category : 'committing' }
ShClassModification >> commit [
	"Phase 2: replace the old classes, metaclasses, class variables and instances at once. The code of the slots runs first, in my process: it can wait or signal an exception to the caller. Then the critical section replaces everything, or nothing when this code still has to run: the commit tries again"

	self maximumAttempts timesRepeat: [
		self prepareValues.
		changes do: [ :change | installer tellEnhancerBeforeReplacing: change ].
		(self critical: [ self replaceOldObjects ]) ifTrue: [ ^ self ].
		self haveClassesChanged ifTrue: [ ^ self error: ('{1} changed during its modification' format: { self rootChange oldClass printString }) ] ].
	ShClassModificationInterruptedError signalFor: self rootChange oldClass attempts: self maximumAttempts
]

{ #category : 'committing' }
ShClassModification >> completeReplacement [
	"After the become, still in the critical section: no other process sees the new classes before the builder enhancers updated what refers to them, nor terminates the modification in between"

	self moveRootToItsNewSuperclass.
	changes do: [ :change | change newClass classPool rehash ].
	changes do: [ :change | self valueOf: [ installer tellEnhancerAfterInstalling: change ] onFailure: [ :exception | errors add: exception ] ]
]

{ #category : 'committing' }
ShClassModification >> critical: aBlock [
	"Evaluate aBlock, and answer its value, in a process of the highest priority: no other process runs meanwhile, unless aBlock waits. My process waits for it instead of raising its own priority: when it is stepped in the debugger, its code runs in the process of the debugger. The other process acts on behalf of mine: the code of a slot sees the process of the caller. A failure is signalled in my process, where the handlers of the caller are"

	| caller end value exception process |
	caller := Processor activeProcess.
	end := Semaphore new.
	process := [
		           [
			           Processor activeProcess
				           evaluate: [
					           value := self valueOf: aBlock onFailure: [ :anException |
						                    exception := anException.
						                    false ] ]
				           onBehalfOf: caller ] ensure: [ end signal ] ] forkAt: Processor highestPriority.
	[ end wait ] ifCurtailed: [ process terminate ].
	exception ifNotNil: [ ShClassModificationInterruptedError signalFor: exception ].
	^ value
]

{ #category : 'finishing' }
ShClassModification >> finish [
	"Phase 3, the classes being replaced: sources, package, protocols and announcements, a class before the classes that refer to it. A failure, of a subscriber for example, does not stop the next steps: one error with the errors of all the failed steps is signalled once all are done"

	changes do: [ :change | change newMetaclass methods do: [ :method | method cachePragmas ] ].
	changes do: [ :change | self finish: change ].
	errors ifNotEmpty: [ ShClassModificationFinishError signalFor: errors ]
]

{ #category : 'finishing' }
ShClassModification >> finish: aChange [
	"The root gets the package and the comment of the definition. Another class keeps them: its definition is written only when it changed."

	| newClass |
	newClass := aChange newClass.
	aChange == self rootChange
		ifTrue: [
			self protect: [ installer recordSuperclassBindingIn: newClass ].
			self protect: [ installer storeSourceCodeOf: newClass ].
			self protect: [ installer updatePackage: newClass ].
			self protect: [ installer comment: newClass ] ]
		ifFalse: [
			aChange isAnonymous ifTrue: [ ^ self ].
			aChange definitionChanged ifTrue: [ self protect: [ installer storeSourceCodeOf: newClass ] ] ].
	self protect: [
		newClass removeEmptyProtocols.
		newClass class removeEmptyProtocols ].
	aChange instanceSideChanged ifTrue: [ self protect: [ installer announceModificationOf: newClass from: aChange announcementCopy ] ].
	aChange classSideChanged ifTrue: [ self protect: [ installer announceModificationOf: newClass class from: aChange announcementCopy class ] ]
]

{ #category : 'committing' }
ShClassModification >> haveClassesChanged [
	"Answer whether another process, or code of a slot, modified a class since the plan"

	^ changes anySatisfy: [ :change | change hasChangedSincePlan ]
]

{ #category : 'planning' }
ShClassModification >> inheritsTheLayoutOfTheRoot: aClass [
	"When the root becomes a bits class, or stops being one, its subclasses take its kind of layout"

	| rootBuilder oldRoot oldLayoutClass newLayoutClass |
	rootBuilder := self rootBuilder.
	oldRoot := rootBuilder oldClass.
	(aClass inheritsFrom: oldRoot) ifFalse: [ ^ false ].
	oldLayoutClass := oldRoot classLayout class.
	newLayoutClass := rootBuilder layoutClass.
	oldLayoutClass == newLayoutClass ifTrue: [ ^ false ].
	(newLayoutClass inheritsFrom: BitsLayout) ifTrue: [ ^ true ].
	(oldLayoutClass inheritsFrom: BitsLayout) ifFalse: [ ^ false ].
	^ rootBuilder slots size ~= oldRoot slots size or: [ oldRoot superclass isNotNil and: [ oldRoot superclass allSlots isNotEmpty ] ]
]

{ #category : 'initialization' }
ShClassModification >> initialize [

	super initialize.
	changes := OrderedCollection new.
	replacedClasses := IdentityDictionary new.
	errors := OrderedCollection new
]

{ #category : 'accessing' }
ShClassModification >> installer: aClassInstaller [

	installer := aClassInstaller
]

{ #category : 'committing' }
ShClassModification >> instanceMigrations [

	^ changes select: [ :change | change instanceMigration isNotNil ] thenCollect: [ :change | change instanceMigration ]
]

{ #category : 'committing' }
ShClassModification >> invalidateBlocks: blocks [
	"These blocks signal an error instead of running"

	| errorBlock |
	errorBlock := [ self error: 'Receiver is invalid. Original Block cannot be evaluated' ] compiledBlock.
	blocks do: [ :block | block compiledBlock: errorBlock ]
]

{ #category : 'private' }
ShClassModification >> isReadOnly: anObject [
	"As Object>>#isReadOnlyObject, without a message to anObject, which can be a proxy"

	<primitive: 163 error: errorCode>
	^ false
]

{ #category : 'committing' }
ShClassModification >> maximumAttempts [

	^ 5
]

{ #category : 'committing' }
ShClassModification >> moveRootToItsNewSuperclass [
	"The become replaced the old classes in the subclasses of the superclass of the root. When the root changes of superclass, it goes from the old one to the new one"

	| rootChange newRoot |
	rootChange := self rootChange.
	newRoot := rootChange newClass.
	rootChange oldSuperclass == newRoot superclass ifTrue: [ ^ self ].
	rootChange oldSuperclass ifNotNil: [ :oldSuperclass | oldSuperclass removeSubclass: newRoot ].
	installer installSubclassInSuperclass: newRoot
]

{ #category : 'applying' }
ShClassModification >> needsToRebuild: anOldClass from: anOldDefinition [
	"Answer whether the builder changes the class itself, not only its package, its tag or its comment"

	| builder |
	builder := self rootBuilder.
	^ (builder superclass == anOldClass superclass and: [ builder metaclassClass == anOldClass class class and: [ builder definition hasSameStructureAs: anOldDefinition ] ]) not
]

{ #category : 'private' }
ShClassModification >> object: anObject isReadOnly: aBoolean [
	"As Object>>#setIsReadOnlyObject:, without a message to anObject, which can be a proxy. The virtual machine refuses read-only weak objects and ephemerons: an instance that becomes one stays writable. This is no error, as the classes are already replaced"

	<primitive: 164 error: errorCode>
	^ nil
]

{ #category : 'planning' }
ShClassModification >> plan: anOldDefinition [
	"Phase 1, without side effect on the system: build the new version of the class and of every class that refers to it, with their methods, and prepare the commit. A failure leaves the system as it was"

	| rootBuilder classes |
	rootBuilder := self rootBuilder.
	(Class includesBehavior: rootBuilder oldClass) ifTrue: [ ^ self error: ('{1} cannot be modified: every metaclass inherits from it' format: { rootBuilder oldClass name }) ].
	rootBuilder validateSlotsOfSubclasses.
	classes := self classesToRebuildFrom: rootBuilder oldClass.
	self build: (ShClassChange builder: rootBuilder oldDefinition: anOldDefinition).
	classes allButFirstDo: [ :class | self build: (self changeOf: class) ]
]

{ #category : 'private' }
ShClassModification >> positionsOfReadOnlyObjectsIn: anArray [
	"Create only an array: see #replaceOldObjects"

	| positions count |
	count := 0.
	1 to: anArray size do: [ :index | (self isReadOnly: (anArray at: index)) ifTrue: [ count := count + 1 ] ].
	count = 0 ifTrue: [ ^ #(  ) ].
	positions := Array new: count.
	count := 0.
	1 to: anArray size do: [ :index | (self isReadOnly: (anArray at: index)) ifTrue: [ positions at: (count := count + 1) put: index ] ].
	^ positions
]

{ #category : 'committing' }
ShClassModification >> prepareValues [
	"Run the code of the slots and of the class variables whose definition changes, for the instances and the classes that have no up to date copy. The instances come first: the code of their slots can change the class side"

	| migrations |
	migrations := self instanceMigrations select: [ :migration | migration runsSlotCode ].
	migrations ifNotEmpty: [
		| collector |
		collector := ShInstanceCollector on: migrations.
		collector collectInstances do: [ :instance | (collector migrationOf: instance) prepareCopyOf: instance ] ].
	changes do: [ :change | change prepareClassSideValues ]
]

{ #category : 'finishing' }
ShClassModification >> protect: aBlock [
	"A failure of aBlock stops aBlock, not the modification. The error keeps a copy of its stack, and is signalled at the end of the modification"

	aBlock on: Error do: [ :error |
		error freeze.
		errors add: error.
		error return ]
]

{ #category : 'committing' }
ShClassModification >> replace: oldObjects by: newObjects [
	"The become. It needs objects that are not read-only: they get the flag back"

	| readOnlyPositions |
	readOnlyPositions := self positionsOfReadOnlyObjectsIn: oldObjects.
	readOnlyPositions do: [ :position | self object: (oldObjects at: position) isReadOnly: false ].
	[ oldObjects elementsForwardIdentityTo: newObjects ] ifCurtailed: [ readOnlyPositions do: [ :position | self object: (oldObjects at: position) isReadOnly: true ] ].
	readOnlyPositions do: [ :position | self object: (newObjects at: position) isReadOnly: true ]
]

{ #category : 'committing' }
ShClassModification >> replaceOldObjects [
	"In the critical section. Answer whether I replaced the old classes. If not, I changed nothing: a class changed, or the code of a slot must run in the process of the caller.
	The instances that appeared or changed since #prepareValues get their copy here first, as a process could create some at each attempt. From the collection of the instances to the become, only this method runs, with primitives and with methods that create no other object than arrays, blocks and the copies: an old class can be one that the installer uses, WriteStream for example, and an instance created after the collection would keep the fields of the old class. So the become replaces every instance of the old classes"

	| oldObjects newObjects collector invalidBlocks instances copies |
	[ self prepareValues ] on: Exception do: [ :exception | ^ false ].
	(self haveClassesChanged or: [ changes anySatisfy: [ :change | change hasClassSideValues not ] ]) ifTrue: [ ^ false ].
	changes do: [ :change |
		change copyClassSideFields.
		change newClass subclasses: change oldClass subclasses ].
	oldObjects := changes flatCollect: [ :change | change oldObjectsToReplace ] as: Array.
	newObjects := changes flatCollect: [ :change | change newObjects ] as: Array.
	collector := ShInstanceCollector on: self instanceMigrations.
	invalidBlocks := self blocksOfShrinkingInstances.

	instances := collector collectInstances.
	copies := collector newVersionsOf: instances.
	copies ifNil: [ ^ false ].
	oldObjects := oldObjects , instances.
	newObjects := newObjects , copies.
	self replace: oldObjects by: newObjects.

	self invalidateBlocks: invalidBlocks.
	self completeReplacement.
	^ true
]

{ #category : 'accessing' }
ShClassModification >> rootBuilder [

	^ installer builder
]

{ #category : 'accessing' }
ShClassModification >> rootChange [

	^ changes first
]

{ #category : 'applying' }
ShClassModification >> updateMetadataOf: aClass [
	"The class stays: only what does not change the class itself is updated"

	installer
		recordSuperclassBindingIn: aClass;
		storeSourceCodeOf: aClass;
		updatePackage: aClass;
		comment: aClass.
	^ aClass
]

{ #category : 'committing' }
ShClassModification >> valueOf: aBlock onFailure: aOneArgumentBlock [
	"In the critical section, where no handler of the caller is. aOneArgumentBlock gets the exception that nothing handled in aBlock, with a copy of its stack. A notification runs its default action, and aBlock goes on"

	^ aBlock on: UnhandledException do: [ :unhandled |
		  | exception |
		  exception := unhandled class == UnhandledError ifTrue: [ unhandled exception ] ifFalse: [ unhandled ].
		  exception freeze.
		  aOneArgumentBlock value: exception ]
]
