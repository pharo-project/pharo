"
I am the registry's entry for a project: what the image knows about it.

- projectSpec: the project spec registered: its repository (and so its version) and its loads (the groups).
- loadedInImage: true when a load put this project in the image, root or dependency (see MetacelloLoadTarget>>#registerResolvedProjectsAsLoaded). My project spec then tells the version in the image and at least the groups loaded. False when the project was only registered (register, lock, get), or loaded before loads registered every project they load: my project spec then tells what was asked, not what the image has.
- locked: a load that reaches this project keeps the version of my project spec.

isInstalled tells whether the image has the project's code: loaded in image, or else by the legacy rule (isInstalledByLegacyRule).
"
Class {
	#name : 'MetacelloProjectRegistration',
	#superclass : 'Object',
	#instVars : [
		'loadedInImage',
		'locked',
		'projectSpec'
	],
	#category : 'Metacello-Core-Registry',
	#package : 'Metacello-Core',
	#tag : 'Registry'
}

{ #category : 'instance creation' }
MetacelloProjectRegistration class >> projectSpec: aProjectSpec [

	^ self new
		  projectSpec: aProjectSpec;
		  yourself
]

{ #category : 'querying' }
MetacelloProjectRegistration class >> projectSpecForClassNamed: aClassName ifAbsent: absentBlock [

	^ MetacelloProjectRegistry registry projectSpecForClassNamed: aClassName ifAbsent: absentBlock
]

{ #category : 'registration' }
MetacelloProjectRegistration class >> registrationForClassNamed: aClassName ifAbsent: absentBlock [
	"This method should not be used but is kept for SmalltalkCI compatibility. Use the same one on MetacelloProjectRegistry."

	^ MetacelloProjectRegistry registry registrationNamed: aClassName ifPresent: [ :registration | registration ] ifAbsent: absentBlock
]

{ #category : 'registration' }
MetacelloProjectRegistration class >> registry [
	"To deprecate once Iceberg is updated"

	^ MetacelloProjectRegistry registry
]

{ #category : 'comparing' }
MetacelloProjectRegistration >> = aRegistration [

	aRegistration class == self class ifFalse: [ ^ false ].
	^ projectSpec className = aRegistration className
]

{ #category : 'accessing' }
MetacelloProjectRegistration >> baseName [
	^ self projectSpec baseName
]

{ #category : 'testing' }
MetacelloProjectRegistration >> canUpgradeTo: aProjectRegistration [

	^ projectSpec canUpgradeTo: aProjectRegistration projectSpec
]

{ #category : 'introspection' }
MetacelloProjectRegistration >> className [

	^ self projectSpec className
]

{ #category : 'accessing' }
MetacelloProjectRegistration >> currentVersionString [

	^ self versionString
]

{ #category : 'accessing' }
MetacelloProjectRegistration >> currentlyLoadedClassesInProject [
	"Used by SmalltalkCI."

	^ self projectSpec currentlyLoadedClassesInVersion asSet
]

{ #category : 'testing' }
MetacelloProjectRegistration >> hasLoadConflicts: aProjectRegistration [

	^ aProjectRegistration projectSpec hasLoadConflicts: self projectSpec
]

{ #category : 'comparing' }
MetacelloProjectRegistration >> hash [

	^ String stringHash: projectSpec metacelloRegistrationHash printString initialHash: 0
]

{ #category : 'testing' }
MetacelloProjectRegistration >> isInstalled [
	"The image has this project's code: loads register every project they load as loaded (see MetacelloLoadTarget>>#registerResolvedProjectsAsLoaded), or the legacy rule says so (see isInstalledByLegacyRule)"

	^ self loadedInImage or: [ self isInstalledByLegacyRule ]
]

{ #category : 'testing' }
MetacelloProjectRegistration >> isInstalledByLegacyRule [
	"Not registered as loaded, but a package its baseline declares is in the image. Images loaded before loads registered every project they load have such registrations, and so do projects only registered, fetched or locked. This tells that some code is there, not which version: resolvers relying on it should say so. To be revisited once images have been reloaded"

	self loadedInImage ifTrue: [ ^ false ].
	^ (Smalltalk globals at: self className asSymbol ifAbsent: [ ^ false ]) allPackageNames anySatisfy: [ :each |
		  self packageOrganizer hasPackage: each ]
]

{ #category : 'accessing' }
MetacelloProjectRegistration >> loadedInImage [
	"True: a load put this project in the image, at the version of my project spec and with at least the groups of its loads. False: my project spec was only registered (register, lock, get, or a load made before loads registered every project they load) and tells nothing about what the image has"

	^ loadedInImage ifNil: [ loadedInImage := false ]
]

{ #category : 'accessing' }
MetacelloProjectRegistration >> loadedInImage: anObject [

	loadedInImage := anObject
]

{ #category : 'accessing' }
MetacelloProjectRegistration >> locked [
    locked ifNil: [ locked := false ].
    ^ locked
]

{ #category : 'accessing' }
MetacelloProjectRegistration >> locked: anObject [

	locked := anObject
]

{ #category : 'printing' }
MetacelloProjectRegistration >> printOn: aStream [

	| descriptions |
	aStream
		nextPutAll: self projectSpec className;
		space;
		nextPutAll: '[baseline]'.
	(descriptions := self repositoryDescriptions) isEmpty ifTrue: [ ^ self ].
	aStream nextPutAll: ' from '.
	descriptions size = 1
		ifTrue: [ aStream nextPutAll: descriptions first ]
		ifFalse: [
				aStream nextPut: ${.
				descriptions do: [ :description | aStream nextPutAll: description ].
				aStream nextPut: $} ]
]

{ #category : 'accessing' }
MetacelloProjectRegistration >> projectName [

	^ self projectSpec name
]

{ #category : 'accessing' }
MetacelloProjectRegistration >> projectSpec [

	^ projectSpec
]

{ #category : 'accessing' }
MetacelloProjectRegistration >> projectSpec: anObject [

	projectSpec := anObject
]

{ #category : 'accessing' }
MetacelloProjectRegistration >> projectVersion [

	^ self projectSpec version
]

{ #category : 'registration' }
MetacelloProjectRegistration >> registerProject [
	"unconditionally register <newRegistration> ... use with care"

	MetacelloProjectRegistry registry registerProjectRegistration: self
]

{ #category : 'accessing' }
MetacelloProjectRegistration >> repositoryDescriptions [

	^ self projectSpec repositoryDescriptions
]

{ #category : 'registration' }
MetacelloProjectRegistration >> unregisterProject [

	MetacelloProjectRegistry registry unregisterProjectRegistration: self
]

{ #category : 'accessing' }
MetacelloProjectRegistration >> versionInfo [
	"Deprecated in Pharo 14"
	^ self
]

{ #category : 'accessing' }
MetacelloProjectRegistration >> versionString [

	^ projectSpec repositoryVersionString
]
