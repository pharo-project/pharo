"
I decide which version of each project a load uses, before anything is recorded or loaded, and answer a `MetacelloResolution`. Recording then follows the resolution and decides nothing.

The engine asks the resolver in its options (#resolver, set with `Metacello>>#resolver:`), `MetacelloInteractiveResolver` by default. A resolver answers its problems as findings of the resolution; the load goes ahead only when there are no errors.

resolution: the `MetacelloResolution` being built. Findings are recorded once, about a subject (see record:kind:text:on:).
source: the `MetacelloRepositorySource` I read repositories, versions and baselines through, the only reader. It creates every repository. The loader gets its repositories from me (see repositoryFor:).
registry: the `MetacelloProjectRegistry` of the projects the image has, the image's own unless one is given (registry:).
user: the `MetacelloUserRequest` asking for the roots, the requester of the roots and the subject of their findings.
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

{ #category : 'findings' }
MetacelloResolver >> warning: aKind text: aString on: aSubject [
	"Record a warning of aKind about aSubject, found outside any requirement: accepted, but to deprecate"

	self
		record: #warning
		kind: aKind
		text: aString
		on: aSubject
]
