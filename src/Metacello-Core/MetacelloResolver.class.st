"
I decide which version of each project a load uses, before anything is recorded or loaded, and answer a MetacelloResolution. Recording then follows the resolution and decides nothing.

The engine asks the resolver in its options (#resolver, set with Metacello>>#resolver:), MetacelloInteractiveResolver by default. A resolver answers its problems as findings of the resolution; the load goes ahead only when there are no errors.

resolution: the MetacelloResolution being built. Findings are recorded once, about a subject (see record:kind:text:on:).
"
Class {
	#name : 'MetacelloResolver',
	#superclass : 'Object',
	#instVars : [
		'resolution'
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

{ #category : 'locating' }
MetacelloResolver >> holdsBaselineOf: aProjectSpec requestedBy: aRequester [
	"Whether the repository aProjectSpec names holds its baseline, for aRequester"

	self subclassResponsibility
]

{ #category : 'locating' }
MetacelloResolver >> installedDescriptionOf: aProjectSpec ifFound: aBlock [
	"Give aBlock the description of the repository the image installed the project aProjectSpec names from, when it is installed"

	self subclassResponsibility
]

{ #category : 'locating' }
MetacelloResolver >> locate: aProjectSpec by: aRequester ifUnknown: aBlock [
	"aProjectSpec when it names a repository. Otherwise the project it names, looked for in this order: at the repository the image has it installed from; in the repository aRequester comes from, when that holds its baseline; in the Pharo source (see MetacelloPharoSource), when it holds its baseline. aBlock is given why when none has it. Each resolver says how it reads the installed projects, writes a spec and checks a baseline"

	| pharoSpec |
	aProjectSpec hasRepository ifTrue: [ ^ aProjectSpec ].
	self installedDescriptionOf: aProjectSpec ifFound: [ :description | ^ self spec: aProjectSpec in: description ].
	aRequester repositoryDescriptionDo: [ :description | "A project of the Pharo source finds its siblings in the Pharo source, the next step anyway"
		description = MetacelloPharoSource repositoryDescription ifFalse: [
			| siblingSpec |
			siblingSpec := self spec: aProjectSpec in: description.
			(self holdsBaselineOf: siblingSpec requestedBy: aRequester) ifTrue: [ ^ siblingSpec ] ] ].
	pharoSpec := self spec: aProjectSpec in: MetacelloPharoSource repositoryDescription.
	(self holdsBaselineOf: pharoSpec requestedBy: aRequester) ifTrue: [ ^ pharoSpec ].
	^ aBlock value: 'Unknown project ' , aProjectSpec name , ': neither the registry nor the Pharo source have it'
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

{ #category : 'resolving' }
MetacelloResolver >> resolveRoots: someProjectSpecs engine: anEngine [
	"Answer a MetacelloResolution whose roots are the projects someProjectSpecs name, in order, each loading what its spec loads (empty for its default groups), with every project those loads reach"

	^ self subclassResponsibility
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
