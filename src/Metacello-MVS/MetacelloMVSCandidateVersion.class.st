"
I am one candidate version of a repository the MVS walk reached: a MetacelloResolvedProject (the project spec asked, its baseline read later if I am selected), my repository (type://owner/name), the path of the code in it, my version, and the candidate that required me (nil for the root, and for what the image already has: then my origin is 'installed').

A project installed from a branch has a branch and a placeholder version; one locked in the registry is locked. Both are pins, kept by my resolved project: nothing the resolution asks changes them. A candidate that loses to a higher version of its repository is superseded: it stays in the report, for debugging.
"
Class {
	#name : 'MetacelloMVSCandidateVersion',
	#superclass : 'Object',
	#instVars : [
		'resolvedProject',
		'repository',
		'version',
		'requiredBy',
		'request'
	],
	#category : 'Metacello-MVS',
	#package : 'Metacello-MVS'
}

{ #category : 'instance creation' }
MetacelloMVSCandidateVersion class >> resolvedProject: aResolvedProject repository: aRepository [
	"A candidate for aResolvedProject, from aRepository (type://owner/name, or a directory as described). Give it its version, and who required it"

	^ self new setResolvedProject: aResolvedProject repository: aRepository
]

{ #category : 'testing' }
MetacelloMVSCandidateVersion >> appliesReplaces [
	"Only the replaces of a root apply"

	^ false
]

{ #category : 'accessing' }
MetacelloMVSCandidateVersion >> baselineFrom: aGraph [
	"The Monticello definitions of my baseline, read from the repository aGraph opens for me, as my version says"

	^ version baselineOf: self from: aGraph
]

{ #category : 'pins' }
MetacelloMVSCandidateVersion >> beLocked [

	resolvedProject beLocked
]

{ #category : 'printing' }
MetacelloMVSCandidateVersion >> chainDisplayNames [
	"How the report names the versions from the root down to me (see chainLine)"

	^ requiredBy chainDisplayNames copyWith: (self isInstalled
			   ifTrue: [ 'installed ' , self displayName ]
			   ifFalse: [ self displayName ])
]

{ #category : 'printing' }
MetacelloMVSCandidateVersion >> chainLine [
	"How the report says who asked, after 'Required by:': the versions from the root down to me, on one line (Moose v13.0.0 > Famix v1.2.1)"

	^ ' > ' join: self chainDisplayNames
]

{ #category : 'accessing' }
MetacelloMVSCandidateVersion >> chainLines [
	"One line per version, from the root down to me"

	^ requiredBy chainLines copyWith: self line
]

{ #category : 'accessing' }
MetacelloMVSCandidateVersion >> chainString [
	"One line per version, from the root down to me"

	^ String lf join: self chainLines
]

{ #category : 'printing' }
MetacelloMVSCandidateVersion >> displayName [
	"How the report names me: my project and version (Famix v1.2.1), or the description of my dev root"

	^ self project , ' ' , version printString
]

{ #category : 'accessing' }
MetacelloMVSCandidateVersion >> fileFormatFrom: aGraph [
	"The format of my packages, read from the repository aGraph opens for me, as my version says"

	^ version fileFormatOf: self from: aGraph
]

{ #category : 'requiring' }
MetacelloMVSCandidateVersion >> isAboutProject: aProjectName [

	^ self project = aProjectName
]

{ #category : 'requiring' }
MetacelloMVSCandidateVersion >> isAboutSameProjectAs: aSubject [

	^ aSubject isAboutProject: self project
]

{ #category : 'testing' }
MetacelloMVSCandidateVersion >> isInstalled [
	"Whether the image already has me: the image required me"

	^ requiredBy requiresInstalledVersions
]

{ #category : 'accessing' }
MetacelloMVSCandidateVersion >> isLocked [

	^ resolvedProject isLocked
]

{ #category : 'testing' }
MetacelloMVSCandidateVersion >> isSameVersionAs: aCandidate [
	"Whether aCandidate is my project at my version (each requirement makes its own candidate)"

	^ self repository = aCandidate repository and: [ self version = aCandidate version ]
]

{ #category : 'findings' }
MetacelloMVSCandidateVersion >> isSelectedIn: aResolution [
	"Whether I am the version aResolution selected for my repository"

	^ aResolution buildList at: repository ifPresent: [ :selected | selected == self ] ifAbsent: [ false ]
]

{ #category : 'findings' }
MetacelloMVSCandidateVersion >> isSupersededIn: aResolution [

	^ aResolution isSupersededSelection: self
]

{ #category : 'accessing' }
MetacelloMVSCandidateVersion >> line [

	^ String streamContents: [ :stream |
			  stream nextPutAll: '  '.
			  self isInstalled ifTrue: [ stream nextPutAll: 'installed ' ].
			  stream
				  nextPutAll: self repository;
				  space;
				  print: version ]
]

{ #category : 'printing' }
MetacelloMVSCandidateVersion >> locate: aString [
	"aString, the one line of a finding about me, saying where it is: in my version, whose baseline asks or was read"

	^ aString , ' in ' , self displayName
]

{ #category : 'testing' }
MetacelloMVSCandidateVersion >> mustReplace [
	"Whether the replaces of my baseline apply: only when the user required me"

	^ requiredBy appliesReplaces
]

{ #category : 'accessing' }
MetacelloMVSCandidateVersion >> printOn: aStream [

	aStream
		nextPutAll: self repository;
		space;
		print: version
]

{ #category : 'printing' }
MetacelloMVSCandidateVersion >> printRequiredByOn: aStream [
	"Who required me, on the line after the text of a finding about me"

	aStream
		lf;
		nextPutAll: 'Required by: ';
		nextPutAll: self chainLine
]

{ #category : 'accessing' }
MetacelloMVSCandidateVersion >> project [
	"The name of my project: its baseline's"
	^ resolvedProject projectSpec className allButFirst: 'BaselineOf' size
]

{ #category : 'accessing' }
MetacelloMVSCandidateVersion >> repository [
	"type://owner/name"

	^ repository
]

{ #category : 'accessing' }
MetacelloMVSCandidateVersion >> repositoryDescription [
	"The Metacello repository description to load me from, as my version says, which also names the project version the graph keeps: my repository at my version (github://o/b:v1.0.0), or for a project in dev mode the description of its dev root as written. A project in dev mode replaces every request of it, so it is never read at a version too: the two kinds of keys never meet"

	^ version descriptionOf: self
]

{ #category : 'accessing' }
MetacelloMVSCandidateVersion >> repositoryDescriptionDo: aBlock [
	"Give aBlock the description of the repository I am loaded from"

	aBlock value: self repositoryDescription
]

{ #category : 'accessing' }
MetacelloMVSCandidateVersion >> request [
	"The MetacelloProjectRequest I was chosen for: findings about me that no requirement holds are about it"

	^ request
]

{ #category : 'accessing' }
MetacelloMVSCandidateVersion >> request: aProjectRequestOrNil [

	request := aProjectRequestOrNil
]

{ #category : 'requests' }
MetacelloMVSCandidateVersion >> requestFor: aProjectSpec [
	"My request for the project aProjectSpec names, which my baseline declares"

	^ MetacelloProjectRequest requester: resolvedProject projectSpec: aProjectSpec
]

{ #category : 'accessing' }
MetacelloMVSCandidateVersion >> requiredBy [
	"Who required me: another candidate version, the user (MetacelloUserRequest) for a root, or the image (MetacelloImageRequest) for what it has installed"

	^ requiredBy
]

{ #category : 'accessing' }
MetacelloMVSCandidateVersion >> requiredBy: aRequester [

	requiredBy := aRequester
]

{ #category : 'testing' }
MetacelloMVSCandidateVersion >> requiresInstalledVersions [

	^ false
]

{ #category : 'accessing' }
MetacelloMVSCandidateVersion >> resolvedProject [
	"My project: the spec asked, at my version once its baseline is read"

	^ resolvedProject
]

{ #category : 'initialization' }
MetacelloMVSCandidateVersion >> setResolvedProject: aResolvedProject repository: aRepository [

	resolvedProject := aResolvedProject.
	repository := aRepository
]

{ #category : 'accessing' }
MetacelloMVSCandidateVersion >> spec [
	"The project spec asked"

	^ resolvedProject projectSpec
]

{ #category : 'accessing' }
MetacelloMVSCandidateVersion >> version [

	^ version
]

{ #category : 'accessing' }
MetacelloMVSCandidateVersion >> version: aVersion [

	version := aVersion
]
