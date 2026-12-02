"
I decide which version of each project a load uses, before anything is recorded or loaded, and answer a MetacelloResolution. Recording then follows the resolution and decides nothing.

The engine asks the resolver in its options (#resolver, set with Metacello>>#resolver:), MetacelloInteractiveResolver by default. A resolver answers its problems as findings of the resolution; the load goes ahead only when there are no errors.
"
Class {
	#name : 'MetacelloResolver',
	#superclass : 'Object',
	#category : 'Metacello-Core-Resolution',
	#package : 'Metacello-Core',
	#tag : 'Resolution'
}

{ #category : 'locating' }
MetacelloResolver >> installedSpecOf: aProjectSpec ifFound: aBlock [
	"Give aBlock the spec of the project aProjectSpec names as the image has it installed, when it does"

	self subclassResponsibility
]

{ #category : 'locating' }
MetacelloResolver >> locate: aProjectSpec by: aRequester ifUnknown: aBlock [
	"aProjectSpec when it names a repository. Otherwise the project it names, looked for in this order: as the image has it installed; in the repository of aRequester, when that holds its baseline; in the Pharo source (see MetacelloPharoSource). aBlock is given why when none has it. Each resolver says how it reads each place"

	aProjectSpec hasRepository ifTrue: [ ^ aProjectSpec ].
	self installedSpecOf: aProjectSpec ifFound: [ :spec | ^ spec ].
	"A project of the Pharo source finds its siblings in the Pharo source, the next step anyway"
	self repositoryOf: aRequester ifFound: [ :description |
		description = MetacelloPharoSource repositoryDescription ifFalse: [
			self
				siblingOf: aProjectSpec
				in: description
				by: aRequester
				ifFound: [ :spec | ^ spec ] ] ].
	self pharoSourceSpecOf: aProjectSpec ifFound: [ :spec | ^ spec ].
	^ aBlock value: 'Unknown project ' , aProjectSpec name , ': neither the registry nor the Pharo source have it'
]

{ #category : 'locating' }
MetacelloResolver >> pharoSourceSpecOf: aProjectSpec ifFound: aBlock [
	"Give aBlock the spec of the project aProjectSpec names from the Pharo source, when the Pharo source holds its baseline"

	self subclassResponsibility
]

{ #category : 'locating' }
MetacelloResolver >> repositoryOf: aRequester ifFound: aBlock [
	"Give aBlock the description of the repository aRequester comes from. Nothing for the user, who asks for the roots from no repository"

	self subclassResponsibility
]

{ #category : 'resolving' }
MetacelloResolver >> resolveRoots: someProjectSpecs engine: anEngine [
	"Answer a MetacelloResolution whose roots are the projects someProjectSpecs name, in order, each loading what its spec loads (empty for its default groups), with every project those loads reach"

	^ self subclassResponsibility
]

{ #category : 'locating' }
MetacelloResolver >> siblingOf: aProjectSpec in: aDescription by: aRequester ifFound: aBlock [
	"Give aBlock the spec of the project aProjectSpec names from the repository aDescription, the one aRequester comes from, when that repository holds its baseline"

	self subclassResponsibility
]
