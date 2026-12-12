"
I am a project of a MetacelloResolution: the project at the version its resolver chose.

- projectSpec: a MetacelloProjectSpec at that version, whose project holds the version spec read from its baseline; its loads are the union of the groups every request asked, the default ones counted as their names. A resolver may create me before reading the baseline, and give me the full spec later (changeVersionTo:).
- requests: the MetacelloProjectRequests for me: who asked (another resolved project, nil for the root) and the project spec they declared, with its groups and findings.
- installsBaseline: true when my resolver read my baseline without installing it; a load then installs my BaselineOf class once the projects are loaded.
- locked: the registry locks this version; nothing the resolution asks changes it.
"
Class {
	#name : 'MetacelloResolvedProject',
	#superclass : 'Object',
	#instVars : [
		'projectSpec',
		'requests',
		'installsBaseline',
		'locked'
	],
	#category : 'Metacello-Core-Resolution',
	#package : 'Metacello-Core',
	#tag : 'Resolution'
}

{ #category : 'instance creation' }
MetacelloResolvedProject class >> projectSpec: aProjectSpec [
	"aProjectSpec is at the chosen version, its project built from that version's baseline"

	^ self new setProjectSpec: aProjectSpec
]

{ #category : 'requests' }
MetacelloResolvedProject >> addRequest: aProjectRequest [
	"Record aProjectRequest for this project and answer it. Groups add up: the project is loaded once, with every group asked, the default ones counted as their names"

	requests add: aProjectRequest.
	projectSpec loads:
		(projectSpec loads , (aProjectRequest loads asArray ifEmpty: [ self version defaultPackageNames asArray ])) asSet asArray.
	^ aProjectRequest
]

{ #category : 'accessing' }
MetacelloResolvedProject >> beInstallingBaseline [

	installsBaseline := true
]

{ #category : 'pins' }
MetacelloResolvedProject >> beLocked [

	locked := true
]

{ #category : 'requests' }
MetacelloResolvedProject >> chainNames [
	"The names of the projects that led to me, from the root, ending with mine"

	^ requests first chain copyWith: self name
]

{ #category : 'accessing' }
MetacelloResolvedProject >> changeVersionTo: aProjectSpec [
	"Another version of the project was chosen: take aProjectSpec, keeping the groups asked so far and who asked them"

	| loads |
	loads := projectSpec loads.
	projectSpec := aProjectSpec copy.
	projectSpec loads: loads
]

{ #category : 'accessing' }
MetacelloResolvedProject >> className [

	^ projectSpec className
]

{ #category : 'accessing' }
MetacelloResolvedProject >> installsBaseline [
	"Its BaselineOf class is not in the image at the chosen version (the resolver read it without installing it): a load installs it once the project is loaded, for the tools"

	^ installsBaseline == true
]

{ #category : 'findings' }
MetacelloResolvedProject >> isAboutProject: aProjectName [

	^ self name = aProjectName
]

{ #category : 'findings' }
MetacelloResolvedProject >> isAboutSameProjectAs: aSubject [

	^ aSubject isAboutProject: self name
]

{ #category : 'pins' }
MetacelloResolvedProject >> isLocked [
	"The registry locks this version: it is never changed"

	^ locked == true
]

{ #category : 'accessing' }
MetacelloResolvedProject >> loadList [
	"The names to load from this project: every group asked"

	^ projectSpec loads
]

{ #category : 'accessing' }
MetacelloResolvedProject >> name [

	^ projectSpec name
]

{ #category : 'printing' }
MetacelloResolvedProject >> printOn: aStream [

	aStream
		nextPutAll: self name;
		nextPutAll: ' from '.
	projectSpec repositoryDescriptions do: [ :each | aStream nextPutAll: each ] separatedBy: [ aStream nextPutAll: ', ' ]
]

{ #category : 'accessing' }
MetacelloResolvedProject >> projectSpec [
	"The project at its chosen version, loading the groups every request asked"

	^ projectSpec
]

{ #category : 'registering' }
MetacelloResolvedProject >> registerAsLoaded [
	"My code is in the image now: register me as loaded, at the version chosen and with the groups loaded. An existing registration (made by a previous load, a register, a lock or a get) takes my spec and keeps its other state"

	| spec |
	spec := projectSpec copy.
	MetacelloProjectRegistry
		registrationNamed: self className
		ifPresent: [ :existing |
			existing
				projectSpec: spec;
				loadedInImage: true ]
		ifAbsent: [
			spec asProjectRegistration
				loadedInImage: true;
				registerProject ]
]

{ #category : 'accessing' }
MetacelloResolvedProject >> repositoryDescriptionDo: aBlock [
	"Give aBlock the description of the repository I am loaded from"

	aBlock value: self projectSpec repositorySpecs first description
]

{ #category : 'findings' }
MetacelloResolvedProject >> request [
	"The MetacelloProjectRequest a finding about me is about: the last one that asked for me"

	^ requests last
]

{ #category : 'requests' }
MetacelloResolvedProject >> requestedBy: aRequester spec: aProjectSpec [
	"Record that aRequester (a resolved project, or the user for a root) asked for this project as aProjectSpec declares it, and answer the MetacelloProjectRequest"

	^ self addRequest: (MetacelloProjectRequest requester: aRequester projectSpec: aProjectSpec)
]

{ #category : 'accessing' }
MetacelloResolvedProject >> requests [
	"The MetacelloProjectRequests that asked for me, in order: the user's first for a root"

	^ requests
]

{ #category : 'accessing' }
MetacelloResolvedProject >> setProjectSpec: aProjectSpec [

	projectSpec := aProjectSpec copy.
	projectSpec loads: #(  ).
	requests := OrderedCollection new
]

{ #category : 'accessing' }
MetacelloResolvedProject >> version [
	"The version spec read from the baseline at the chosen version"

	^ projectSpec version
]
