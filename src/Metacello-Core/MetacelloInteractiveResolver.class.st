"
I am Metacello's default resolver: a project takes the version its dependents declare, and whenever that conflicts with what is already registered (an upgrade, a downgrade, a conflict, a lock), I ask: I signal a notification that the script's handlers (onUpgrade:, onDowngrade:, onConflict:, onLock:) or the user answer. I load the baseline of each project I choose, and register it.

engine: the MetacelloScriptEngine resolving, for its loader, options and handlers.
resolution: the MetacelloResolution being built.
requester: the name of the project whose references I am visiting.
path: the projects whose references I am visiting, the outermost first: a project reached again on it is a dependency cycle.
"
Class {
	#name : 'MetacelloInteractiveResolver',
	#superclass : 'MetacelloResolver',
	#instVars : [
		'engine',
		'resolution',
		'requester',
		'path'
	],
	#category : 'Metacello-Core-Resolution',
	#package : 'Metacello-Core',
	#tag : 'Resolution'
}

{ #category : 'resolving' }
MetacelloInteractiveResolver >> addRootFor: aProjectSpec ifUnknown: aBlock [
	"Add the root aProjectSpec names to the resolution, at the version it asks, loading what it loads, and answer it. It takes the version asked over the registry when that is an upgrade, and always when aProjectSpec is in dev mode. A root named without a repository is looked for first (see locate:by:ifUnknown:): when it is found nowhere, the error is reported and aBlock answers"

	| located rootSpec root |
	located := self locate: aProjectSpec by: requester ifUnknown: [ :text |
		           self reportUnknown: aProjectSpec text: text by: MetacelloUserRequest new.
		           ^ aBlock value ].
	[
		[ rootSpec := (self registrationFor: located) projectSpec copy ]
			on: MetacelloAllowProjectUpgrade
			do: [ :notification | notification resume: notification newProjectRegistration ] ]
		on: MetacelloAllowConflictingProjectUpgrade
		do: [ :notification |
			aProjectSpec isDev
				ifTrue: [ notification resume: notification newProjectRegistration ]
				ifFalse: [ notification pass ] ].
	"The root keeps the dev mark of the spec asked: references to its project look for it (see devRootFor:ifFound:)"
	aProjectSpec isDev ifTrue: [ rootSpec beDev ].
	rootSpec ensureProjectLoadedWithEngine: engine.
	root := MetacelloResolvedProject projectSpec: rootSpec.
	resolution addRoot: root.
	root requestedBy: MetacelloUserRequest new spec: (rootSpec copy
		 loads: aProjectSpec loads;
		 yourself).
	^ root
]

{ #category : 'visiting' }
MetacelloInteractiveResolver >> devRootFor: aProjectSpec ifFound: aBlock [
	"Give aBlock the root in dev mode of the project aProjectSpec asks for, when there is one. The roots are added before any reference is visited, each keeping the dev mark of the spec the script gave (see addRootFor:), so the resolution itself knows them: no separate list of dev projects is kept"

	| project |
	project := resolution projectFor: aProjectSpec ifAbsent: [ ^ self ].
	project projectSpec isDev ifTrue: [ aBlock value: project ]
]

{ #category : 'locating' }
MetacelloInteractiveResolver >> installedSpecOf: aProjectSpec ifFound: aBlock [
	"The version registered"

	MetacelloProjectRegistry
		registrationNamed: aProjectSpec className
		ifPresent: [ :existing | aBlock value: existing projectSpec copy ]
		ifAbsent: [ ]
]

{ #category : 'private' }
MetacelloInteractiveResolver >> path [
	"The projects whose references are being visited, the outermost first"

	^ path ifNil: [ path := OrderedCollection new ]
]

{ #category : 'locating' }
MetacelloInteractiveResolver >> pharoSourceSpecOf: aProjectSpec ifFound: aBlock [
	"The image may already have its baseline: it is then not read again (see MetacelloMonticelloLoader>>loadProject:engine:), and the Pharo source is not even opened"

	| description |
	description := MetacelloPharoSource repositoryDescription.
	((Smalltalk globals includesKey: aProjectSpec className asSymbol) or: [
		 self repository: description holdsBaselineOf: aProjectSpec ]) ifTrue: [
		aBlock value: (self spec: aProjectSpec in: description) ]
]

{ #category : 'private' }
MetacelloInteractiveResolver >> prepare: aProjectSpec registering: aRegistration [
	"Read the baseline of the version chosen, give it the strictness its dependent declared, and register it, so a later request is compared with it"

	aProjectSpec ensureProjectLoadedWithEngine: engine.
	aProjectSpec project version strict: aProjectSpec strict.
	aRegistration registerProject
]

{ #category : 'private' }
MetacelloInteractiveResolver >> registrationFor: aProjectSpec [
	"A project already registered is reconciled with aProjectSpec (locks, upgrades, downgrades and conflicts, answered by the engine's handlers); any other is taken as declared"

	^ MetacelloProjectRegistry
		  registrationNamed: aProjectSpec className
		  ifPresent: [ :existing | engine resolvePresentProject: existing new: aProjectSpec asProjectRegistration ]
		  ifAbsent: [ aProjectSpec asProjectRegistration ]
]

{ #category : 'private' }
MetacelloInteractiveResolver >> reportCycleAt: aResolvedProject [
	"aResolvedProject requires itself through the projects after it on the path: report the cycle on its last request"

	| cycle |
	cycle := (path copyFrom: (path indexOf: aResolvedProject) to: path size) copyWith: aResolvedProject.
	resolution addFinding: (MetacelloResolutionFinding
			 error: #cycle
			 text: 'Dependency cycle: ' , (' -> ' join: (cycle collect: [ :each | each name ]))
			 request: aResolvedProject requests last)
]

{ #category : 'private' }
MetacelloInteractiveResolver >> reportUnknown: aProjectSpec text: aString by: aRequester [
	"aRequester asked for aProjectSpec, named without a repository and found nowhere (see locate:by:ifUnknown:)"

	resolution addFinding: (MetacelloResolutionFinding
		 error: #unknownProject
		 text: aString
		 request: (MetacelloProjectRequest requester: aRequester projectSpec: aProjectSpec))
]

{ #category : 'locating' }
MetacelloInteractiveResolver >> repository: aDescription holdsBaselineOf: aProjectSpec [

	^ (MetacelloPlatform current
		   createRepository: (MetacelloRepositorySpec description: aDescription)
		   pharoSource: engine pharoSource) packageNamed: aProjectSpec className ifPresent: [ :version | true ] ifAbsent: [ false ]
]

{ #category : 'locating' }
MetacelloInteractiveResolver >> repositoryOf: aRequester ifFound: aBlock [
	"aRequester is the project whose references are visited, or nil while the roots are added"

	aRequester ifNil: [ ^ self ].
	aBlock value: aRequester projectSpec repositorySpecs first description
]

{ #category : 'resolving' }
MetacelloInteractiveResolver >> resolveRoots: someProjectSpecs engine: anEngine [
	"Add a root for each of someProjectSpecs, in order, then walk the references of each. A root takes the version asked, even over the registry (an upgrade of a root is always allowed). A root marked dev is never replaced: every reference to its project takes it (see visitProjectReference:). A root found nowhere stops it there, an error of the resolution"

	| roots |
	self setEngine: anEngine.
	roots := someProjectSpecs collect: [ :each | self addRootFor: each ifUnknown: [ ^ resolution ] ].
	roots do: [ :each | self visitReferencesOf: each ].
	^ resolution
]

{ #category : 'private' }
MetacelloInteractiveResolver >> setEngine: anEngine [

	engine := anEngine.
	resolution := MetacelloResolution new
]

{ #category : 'locating' }
MetacelloInteractiveResolver >> siblingOf: aProjectSpec in: aDescription by: aRequester ifFound: aBlock [
	"In the repository as it is now: the default resolver reads no versions"

	(self repository: aDescription holdsBaselineOf: aProjectSpec) ifTrue: [ aBlock value: (self spec: aProjectSpec in: aDescription) ]
]

{ #category : 'locating' }
MetacelloInteractiveResolver >> spec: aProjectSpec in: aDescription [
	"A copy of aProjectSpec naming the repository aDescription"

	^ aProjectSpec copy
		  repository: aDescription;
		  yourself
]

{ #category : 'visiting' }
MetacelloInteractiveResolver >> visitDevReference: aProjectSpec of: aRoot [
	"aProjectSpec asks for a project in dev mode, whose root is aRoot: it takes the root, at the root's version, whatever version it asks and without asking the handlers, and adds the groups it asks; the root's references are visited again when its groups grew"

	| loadsBefore |
	loadsBefore := aRoot loadList asSet.
	aRoot requestedBy: requester spec: (aProjectSpec copy
			 loads: (aProjectSpec loadListForVersion: aRoot version);
			 yourself).
	aRoot loadList asSet ~= loadsBefore ifTrue: [ self visitReferencesOf: aRoot ]
]

{ #category : 'visiting' }
MetacelloInteractiveResolver >> visitGroupSpec: aGroupSpec [
	"Groups need no version"

	
]

{ #category : 'visiting' }
MetacelloInteractiveResolver >> visitPackageSpec: aPackageSpec [
	"Packages need no version"

	
]

{ #category : 'visiting' }
MetacelloInteractiveResolver >> visitProjectReference: aProjectReferenceSpec [
	"A locked project is left as it is, and a project in dev mode keeps its root (see visitDevReference:of:). A project named without a repository is looked for first (see locate:by:ifUnknown:): when it is found nowhere, the error is reported and the reference skipped. Otherwise the registry decides between the version registered and the one declared (the script's handlers answer upgrades, downgrades and conflicts). A project already resolved gets the groups asked added and, when the handlers chose another version, takes it; its references are visited again when its version or its groups changed"

	| reference located registration registered toLoad project loadsBefore changed |
	reference := aProjectReferenceSpec projectReference.
	reference isLocked ifTrue: [ ^ self ].
	self devRootFor: reference ifFound: [ :root | ^ self visitDevReference: reference of: root ].

	located := self locate: reference by: requester ifUnknown: [ :text | ^ self reportUnknown: reference text: text by: requester ].
	registration := self registrationFor: located.
	registered := registration projectSpec.
	toLoad := (registered compareEqual: reference)
		          ifTrue: [ reference ]
		          ifFalse: [
			          registered copy
				          mergeScriptLoads: reference;
				          yourself ].

	changed := false.
	project := resolution projectFor: toLoad ifAbsent: [ nil ].
	project
		ifNil: [
			self prepare: toLoad registering: registration.
			project := resolution add: (MetacelloResolvedProject projectSpec: toLoad) ]
		ifNotNil: [
			(project projectSpec hasLoadConflicts: toLoad) ifTrue: [
				self prepare: toLoad registering: registration.
				project changeVersionTo: toLoad.
				changed := true ] ].
	loadsBefore := project loadList asSet.
	project requestedBy: requester spec: (reference copy
		 loads: (registered loadListForVersion: project version);
		 yourself).
	(changed or: [ project loadList asSet ~= loadsBefore ]) ifTrue: [ self visitReferencesOf: project ]
]

{ #category : 'visiting' }
MetacelloInteractiveResolver >> visitProjectSpec: aProjectSpec [
	"Only project references take part in resolution"

	
]

{ #category : 'private' }
MetacelloInteractiveResolver >> visitReferencesOf: aResolvedProject [
	"Visit the references of aResolvedProject, unless it is already on the path being visited: a project requiring itself through others cannot be loaded in any order, an error of the resolution"

	(self path includes: aResolvedProject) ifTrue: [ ^ self reportCycleAt: aResolvedProject ].
	self path addLast: aResolvedProject.
	[ self visitReferencesOf: aResolvedProject version loads: aResolvedProject loadList requester: aResolvedProject ] ensure: [
		self path removeLast ]
]

{ #category : 'private' }
MetacelloInteractiveResolver >> visitReferencesOf: aVersionSpec loads: aCollectionOfNames requester: aResolvedProjectOrNil [
	"Resolve the projects loading aCollectionOfNames from aVersionSpec reaches, as asked by aResolvedProjectOrNil"

	| previousRequester |
	previousRequester := requester.
	requester := aResolvedProjectOrNil.
	[ (aVersionSpec packageSpecsInLoadOrderFor: aCollectionOfNames) do: [ :each | each acceptVisitor: self ] ] ensure: [
		requester := previousRequester ]
]
