"
I am Metacello's default resolver: a project takes the version its dependents declare, and whenever that conflicts with what is already registered (an upgrade, a downgrade, a conflict, a lock), I ask: I signal a notification that the script's handlers (onUpgrade:, onDowngrade:, onConflict:, onLock:) or the user answer. I read the baseline of each project I choose, and register it.

A version can be a pattern (v1.*, v1.2.?): I take the latest version of the repository that matches it (see chooseVersionOf:about:ifFail:).

I load each baseline into the image as I read it, through the loader (see readBaselineOf:about:ifFail:): a baseline may use the other classes of its package, such as BaselineOfPharo's PharoExternalProject. Only `MetacelloMVSResolver` reads baselines in a sandbox, installed nowhere. A baseline missing or failing is an error of the resolution.

engine: the MetacelloScriptEngine resolving, for its loader, options and handlers.
requester: the MetacelloResolvedProject whose references I am visiting.
path: the projects whose references I am visiting, the outermost first: a project reached again on it is a dependency cycle.
"
Class {
	#name : 'MetacelloInteractiveResolver',
	#superclass : 'MetacelloResolver',
	#instVars : [
		'engine',
		'requester',
		'path'
	],
	#category : 'Metacello-Core-Resolution',
	#package : 'Metacello-Core',
	#tag : 'Resolution'
}

{ #category : 'resolving' }
MetacelloInteractiveResolver >> addRootFor: aProjectSpec ifFail: aBlock [
	"Add the root aProjectSpec names to the resolution, at the version it asks, loading what it loads, and answer it. It takes the version asked over the registry when that is an upgrade, and always when aProjectSpec is in dev mode. When its baseline cannot be read, the error is reported and aBlock answers (see readBaselineOf:about:ifFail:)"

	| rootSpec root |
	[
		[ rootSpec := (self registrationFor: aProjectSpec) projectSpec copy ]
			on: MetacelloAllowProjectUpgrade
			do: [ :notification | notification resume: notification newProjectRegistration ] ]
		on: MetacelloAllowConflictingProjectUpgrade
		do: [ :notification |
				aProjectSpec isDev
					ifTrue: [ notification resume: notification newProjectRegistration ]
					ifFalse: [ notification pass ] ].
	"The root keeps the dev mark of the spec asked: references to its project look for it (see devRootFor:ifFound:)"
	aProjectSpec isDev ifTrue: [ rootSpec beDev ].
	self readBaselineOf: rootSpec about: user ifFail: aBlock.
	root := MetacelloResolvedProject projectSpec: rootSpec.
	resolution addRoot: root.
	root requestedBy: user spec: (rootSpec copy
			 loads: aProjectSpec loads;
			 yourself).
	^ root
]

{ #category : 'versions' }
MetacelloInteractiveResolver >> chooseVersionIn: aDescription about: aSubject ifFail: aBlock [
	"aDescription at the latest version that matches the pattern it names: github://owner/name:v1.4.0/src for github://owner/name:v1.*/src. aDescription itself when it names no pattern. Prereleases do not match. When no version matches, or the versions cannot be read, the error is about aSubject, and aBlock answers"

	self source patternOf: aDescription ifFound: [ :pattern |
			| repository versions |
			repository := self source withoutPattern: aDescription.
			versions := (self source versionsOf: repository ifFail: [ :text |
				             self error: #repositoryFailure text: text on: aSubject.
				             ^ aBlock value ])
				            collect: [ :each | each name ]
				            thenSelect: [ :each | MetacelloSemanticVersionNumber isSemanticVersion: each ].
			versions := (versions collect: [ :each | MetacelloSemanticVersionNumber fromVersionString: each ]) select: [ :each |
				            each isPrerelease not and: [ each matchesPattern: pattern ] ].
			versions ifEmpty: [
					self error: #missingVersion text: repository , ' has no version that matches ' , pattern on: aSubject.
					^ aBlock value ].
			^ aDescription copyReplaceAll: ':' , pattern with: ':' , (versions detectMax: [ :each | each ]) string ].
	^ aDescription
]

{ #category : 'versions' }
MetacelloInteractiveResolver >> chooseVersionOf: aProjectSpec about: aSubject ifFail: aBlock [
	"aProjectSpec asking a version instead of the pattern it names, if any (see chooseVersionIn:about:ifFail:)"

	| descriptions chosen |
	descriptions := aProjectSpec repositoryDescriptions.
	chosen := descriptions collect: [ :each | self chooseVersionIn: each about: aSubject ifFail: [ ^ aBlock value ] ].
	chosen = descriptions ifTrue: [ ^ aProjectSpec ].
	^ aProjectSpec copy
		  repositories: MetacelloRepositoriesSpec new;
		  in: [ :spec | chosen do: [ :each | spec repository: each ] ];
		  yourself
]

{ #category : 'visiting' }
MetacelloInteractiveResolver >> devRootFor: aProjectSpec ifFound: aBlock [
	"Give aBlock the root in dev mode of the project aProjectSpec asks for, when there is one. The roots are added before any reference is visited, each keeping the dev mark of the spec the script gave (see addRootFor:), so the resolution itself knows them: no separate list of dev projects is kept"

	| project |
	project := resolution projectFor: aProjectSpec ifAbsent: [ ^ self ].
	project projectSpec isDev ifTrue: [ aBlock value: project ]
]

{ #category : 'private' }
MetacelloInteractiveResolver >> path [
	"The projects whose references are being visited, the outermost first"

	^ path ifNil: [ path := OrderedCollection new ]
]

{ #category : 'baselines' }
MetacelloInteractiveResolver >> prepare: aProjectSpec registering: aRegistration about: aSubject ifFail: aBlock [
	"Read the baseline of the version chosen (see readBaselineOf:about:ifFail:), give it the strictness its dependent declared, and register it before its references are visited: in a dependency cycle, a reference back to the project is then compared with the version chosen, not with the image's. The registration is safe: the engine resolves on a copy of the registry, kept only when a load succeeds (see MetacelloProjectRegistry class>>copyRegistryDuring:commitIfSuccess:)"

	self readBaselineOf: aProjectSpec about: aSubject ifFail: aBlock.
	aProjectSpec project version strict: aProjectSpec strict.
	aRegistration registerProject
]

{ #category : 'baselines' }
MetacelloInteractiveResolver >> readBaselineOf: aProjectSpec about: aSubject ifFail: aBlock [
	"Give aProjectSpec the project its baseline builds, loading its BaselineOf into the image as it is read (see MetacelloProjectSpec>>ensureProjectLoadedWithEngine:): a baseline may use the other classes of its package. Nothing is left to install after the load: only MetacelloMVSResolver reads baselines in a sandbox, installed nowhere. Whatever reading fails with is an error about aSubject, and aBlock answers"

	"The baseline is third-party code: whatever it fails with is an error of the resolution"

	[ aProjectSpec ensureProjectLoadedWithEngine: engine ]
		on: Error
		do: [ :error |
			self error: #baselineFailure text: aProjectSpec name , ': ' , error description on: aSubject.
			^ aBlock value ]
]

{ #category : 'private' }
MetacelloInteractiveResolver >> registrationFor: aProjectSpec [
	"A project already registered is reconciled with aProjectSpec (locks, upgrades, downgrades and conflicts, answered by the engine's handlers); any other is taken as declared"

	^ self registry
		  registrationNamed: aProjectSpec className
		  ifPresent: [ :existing | engine resolvePresentProject: existing new: aProjectSpec asProjectRegistration ]
		  ifAbsent: [ aProjectSpec asProjectRegistration ]
]

{ #category : 'private' }
MetacelloInteractiveResolver >> reportCycleAt: aResolvedProject [
	"aResolvedProject requires itself through the projects after it on the path: report the cycle about it"

	| cycle |
	cycle := (path copyFrom: (path indexOf: aResolvedProject) to: path size) copyWith: aResolvedProject.
	self error: #cycle text: 'Dependency cycle: ' , (' -> ' join: (cycle collect: [ :each | each name ])) on: aResolvedProject
]

{ #category : 'resolving' }
MetacelloInteractiveResolver >> resolveRoots: someProjectSpecs engine: anEngine [
	"Add a root for each of someProjectSpecs, in order, then walk the references of each. A root takes the version asked, even over the registry (an upgrade of a root is always allowed). A root marked dev is never replaced: every reference to its project takes it (see visitProjectReference:). A root named without a repository is looked for first (see locateRoots:ifUnknown:): one found nowhere, or whose baseline cannot be read, stops it there, an error of the resolution"

	| roots |
	self setEngine: anEngine.
	roots := someProjectSpecs collect: [ :each | self chooseVersionOf: each about: user ifFail: [ ^ resolution ] ].
	roots := (self locateRoots: roots ifUnknown: [ ^ resolution ]) collect: [ :each | self addRootFor: each ifFail: [ ^ resolution ] ].
	roots do: [ :each | self visitReferencesOf: each ].
	^ resolution
]

{ #category : 'private' }
MetacelloInteractiveResolver >> setEngine: anEngine [

	engine := anEngine.
	resolution := MetacelloResolution new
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
	"A locked project is left as it is, and a project in dev mode keeps its root (see visitDevReference:of:). A project named without a repository is looked for first (see locate:by:ifUnknown:ifFail:): when it is found nowhere, or a repository to look in cannot be read, the error is reported and the reference skipped. Otherwise the registry decides between the version registered and the one declared (the script's handlers answer upgrades, downgrades and conflicts). A project already resolved gets the groups asked added and, when the handlers chose another version, takes it; its references are visited again when its version or its groups changed. A reference whose baseline cannot be read is skipped, its error reported (see readBaselineOf:about:ifFail:)"

	| reference located registration registered toLoad project loadsBefore changed |
	reference := aProjectReferenceSpec projectReference.
	reference isLocked ifTrue: [ ^ self ].
	self devRootFor: reference ifFound: [ :root | ^ self visitDevReference: reference of: root ].
	reference := self chooseVersionOf: reference about: requester ifFail: [ ^ self ].

	located := self
		           locate: reference
		           by: requester
		           ifUnknown: [ :text | ^ self error: #unknownProject text: text on: requester ]
		           ifFail: [ :text | ^ self error: #repositoryFailure text: text on: requester ].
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
			self prepare: toLoad registering: registration about: requester ifFail: [ ^ self ].
			project := resolution add: (MetacelloResolvedProject projectSpec: toLoad) ]
		ifNotNil: [
			(project isAtVersionOf: toLoad) ifFalse: [
				self prepare: toLoad registering: registration about: requester ifFail: [ ^ self ].
				project changeVersionTo: toLoad.
				changed := true ] ].
	loadsBefore := project loadList asSet.
	project requestedBy: requester spec: (reference copy
		 loads: (registered loadListForVersion: project version);
		 yourself).
	"Visit its references only when there is something new to visit, or to report a cycle"
	(changed or: [ project loadList asSet ~= loadsBefore or: [ self path includes: project ] ]) ifTrue: [ self visitReferencesOf: project ]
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
