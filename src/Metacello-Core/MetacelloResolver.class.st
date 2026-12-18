"
I decide which version of each project a load uses, before anything is recorded or loaded, and answer a `MetacelloResolution`. Recording then follows the resolution and decides nothing.

The engine asks the resolver in its options (#resolver, set with `Metacello>>#resolver:`), `MetacelloInteractiveResolver` by default. A resolver answers its problems as findings of the resolution; the load goes ahead only when there are no errors.

resolution: the `MetacelloResolution` being built. Findings are recorded once, about a subject (see record:kind:text:on:).
source: the `MetacelloRepositorySource` I read repositories, versions and baselines through, the only reader. It creates every repository, the pharo:// ones from the script's Pharo version, given by the engine when it hands me out (see `MetacelloScriptEngine>>resolver`). The loader gets its repositories from me (see repositoryFor:).
registry: the `MetacelloProjectRegistry` of the projects the image has, the image's own unless one is given (registry:). It is the first place a project named without a repository is looked for (see locate:by:ifUnknown:).
user: the `MetacelloUserRequest` asking for the roots, the requester of the roots and the subject of their findings (see locateRoots:ifUnknown:).
"
Class {
	#name : 'MetacelloResolver',
	#superclass : 'Object',
	#instVars : [
		'resolution',
		'registry',
		'user',
		'source'
	],
	#category : 'Metacello-Core-Resolution',
	#package : 'Metacello-Core',
	#tag : 'Resolution'
}

{ #category : 'findings' }
MetacelloResolver >> error: aKind text: aString on: aSubject [
	"Record an error of aKind about aSubject, found outside any requirement"

	self
		record: #error
		kind: aKind
		text: aString
		on: aSubject
]

{ #category : 'baselines' }
MetacelloResolver >> hasBaselineOf: aProjectSpec [
	"Whether the image has the BaselineOf class of aProjectSpec, and my registry has it from the repository aProjectSpec names: that class is the baseline asked, no need to read it again"

	(self class environment includesKey: aProjectSpec className asSymbol) ifFalse: [ ^ false ].
	^ self registry
		  registrationNamed: aProjectSpec className
		  ifPresent: [ :registration | registration repositoryDescriptions includesAll: aProjectSpec repositoryDescriptions ]
		  ifAbsent: [ false ]
]

{ #category : 'initialization' }
MetacelloResolver >> initialize [

	super initialize.
	user := MetacelloUserRequest new
]

{ #category : 'locating' }
MetacelloResolver >> locate: aProjectSpec by: aRequester ifUnknown: aBlock ifFail: aFailBlock [
	"aProjectSpec when it names a repository. Otherwise the project it names, looked for in the order below. aBlock is given why when none has it. aFailBlock is given why when a repository to look in cannot be read: the search stops there, it cannot say the project is not there. Each resolver says how it writes a spec and checks a baseline"

	| pharoSpec |
	aProjectSpec hasRepository ifTrue: [ ^ aProjectSpec ].
	"1. The registry: the repository the project is installed, registered or locked from"
	self registeredDescriptionOf: aProjectSpec ifFound: [ :description | ^ self spec: aProjectSpec in: description ].
	"2. The repository aRequester comes from, when it holds the baseline: a sibling of aRequester"
	aRequester repositoryDescriptionDo: [ :description | "A project of the Pharo version finds its siblings in the Pharo version, the next step anyway"
		description = MetacelloPharoVersion repositoryDescription ifFalse: [
			| siblingSpec |
			siblingSpec := self spec: aProjectSpec in: description.
			(self repositoryHoldsBaselineOf: siblingSpec ifFail: aFailBlock) ifTrue: [ ^ siblingSpec ] ] ].
	"3. The Pharo version (see MetacelloPharoVersion), when it holds the baseline"
	pharoSpec := self spec: aProjectSpec in: MetacelloPharoVersion repositoryDescription.
	(self repositoryHoldsBaselineOf: pharoSpec ifFail: aFailBlock) ifTrue: [ ^ pharoSpec ].
	^ aBlock value: 'Unknown project ' , aProjectSpec name , ': neither the registry nor the Pharo version have it'
]

{ #category : 'locating' }
MetacelloResolver >> locateRoots: someProjectSpecs ifUnknown: aBlock [
	"The projects of the roots someProjectSpecs name, in order, the user asking for each (see locate:by:ifUnknown:ifFail:). When one is found nowhere, or a repository to look in cannot be read, the error is reported and aBlock answers"

	^ someProjectSpecs collect: [ :each |
		  self
			  locate: each
			  by: user
			  ifUnknown: [ :text |
				  self error: #unknownProject text: text on: user.
				  ^ aBlock value ]
			  ifFail: [ :text |
				  self error: #repositoryFailure text: text on: user.
				  ^ aBlock value ] ]
]

{ #category : 'repositories' }
MetacelloResolver >> pharoVersion [
	"The Pharo version of the script, kept by my source (see MetacelloRepositorySource>>pharoVersion)"

	^ self source pharoVersion
]

{ #category : 'repositories' }
MetacelloResolver >> pharoVersion: aPharoVersion [
	"Read the projects written pharo:// from aPharoVersion (see MetacelloPharoVersion), given by the engine when it hands me out (see MetacelloScriptEngine>>resolver)"

	self source pharoVersion: aPharoVersion
]

{ #category : 'findings' }
MetacelloResolver >> record: aSeverity kind: aKind text: aString on: aSubject [
	"Keep a problem once, about the request of aSubject: found outside any requirement"

	resolution
		findingKind: aKind
		severity: aSeverity
		text: aString
		about: aSubject
		ifNone: [
				resolution
					add: (MetacelloResolutionFinding
							 severity: aSeverity
							 kind: aKind
							 text: aString
							 request: aSubject request)
					about: aSubject ]
]

{ #category : 'locating' }
MetacelloResolver >> registeredDescriptionOf: aProjectSpec ifFound: aBlock [
	"Give aBlock the description of the repository the registry has the project aProjectSpec names from: installed, or only registered or locked (see Metacello>>register and Metacello>>lock)"

	self registry
		registrationNamed: aProjectSpec className
		ifPresent: [ :registration | aBlock value: registration repositoryDescriptions first ]
		ifAbsent: [  ]
]

{ #category : 'accessing' }
MetacelloResolver >> registry [
	"The registry of the projects the image has: the image's own, unless one was given (registry:)"

	^ registry ifNil: [ registry := MetacelloProjectRegistry registry ]
]

{ #category : 'accessing' }
MetacelloResolver >> registry: aMetacelloProjectRegistry [

	registry := aMetacelloProjectRegistry
]

{ #category : 'repositories' }
MetacelloResolver >> repositoryFor: aRepositorySpec [
	"The repository aRepositorySpec names, created by my source (see MetacelloRepositorySource>>repositoryFor:)"

	^ self source repositoryFor: aRepositorySpec
]

{ #category : 'locating' }
MetacelloResolver >> repositoryHoldsBaselineOf: aProjectSpec ifFail: aBlock [
	"Whether the repository aProjectSpec names holds its baseline, read as its description is written (see MetacelloRepositorySource>>repositoryHoldsBaselineOf:ifFail:)"

	^ self source repositoryHoldsBaselineOf: aProjectSpec ifFail: aBlock
]

{ #category : 'resolving' }
MetacelloResolver >> resolveRoots: someProjectSpecs engine: anEngine [
	"Answer a MetacelloResolution whose roots are the projects someProjectSpecs name, in order, each loading what its spec loads (empty for its default groups), with every project those loads reach"

	^ self subclassResponsibility
]

{ #category : 'accessing' }
MetacelloResolver >> source [
	"The MetacelloRepositorySource I read repositories, versions and baselines from: the only reader"

	^ source ifNil: [ source := MetacelloRepositorySource new ]
]

{ #category : 'accessing' }
MetacelloResolver >> source: aVersionSource [

	source := aVersionSource
]

{ #category : 'locating' }
MetacelloResolver >> spec: aProjectSpec in: aDescription [
	"A spec asking the repository aDescription for the project aProjectSpec names, loading what it loads"

	self subclassResponsibility
]

{ #category : 'findings' }
MetacelloResolver >> warning: aKind text: aString on: aSubject [
	"Record a warning of aKind about aSubject, found outside any requirement: accepted, but to deprecate"

	self
		record: #warning
		kind: aKind
		text: aString
		on: aSubject
]
