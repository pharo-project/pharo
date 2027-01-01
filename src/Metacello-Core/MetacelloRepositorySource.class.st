"
I am the only reader of repositories, for both resolvers: I create each repository once (repositoryFor:, repositoryAt:), and answer the versions of a repository (each with a name and a date, like a git tag) and the definitions of a baseline (a `MetacelloBaselineDefinitions`). I answer data only: the resolvers run baselines (see `MetacelloMVSGraph`).

I read real repositories: I ask the repository I create for a repository string (Iceberg's when it integrates, the Pharo version's for pharo://) for its versions (`MCRepository>>versions`) and for the baseline at a version (the version reads it, see `MetacelloSemanticVersionNumber>>baselineOf:in:from:`). I remember the versions I read, so a repository is asked once. Fetching, caching and reading files are the repository's.

`baselineOf:in:at:` takes a project name, a repository (type://owner/name) and a version. The version says how to read: at a tag (`MetacelloSemanticVersionNumber`) or as its description is written (`MetacelloDevVersion`). repositoryHoldsBaselineOf: answers whether the repository a spec names holds its baseline, to find a project named without a repository (see `MetacelloResolver>>locate:by:ifUnknown:`).

I never signal: the repository is not ours, so what it fails with becomes a problem of the definitions, or the value of the failure block for versions. Repositories that know no versions (Monticello's) answer none, so nothing of them is ever selected.

pharoVersion: the `MetacelloPharoVersion` the pharo:// repositories are read from, given by the resolver (see `MetacelloScriptEngine>>resolver`), or the image's own.
repositories: description -> the repository created for it.
versions: repository -> the versions it published, as read once.

Subclasses answer from elsewhere: `MetacelloMVSRecordedRepositorySource` (versions and baselines given up front: replayed from a recording, or written by hand in tests), `MetacelloMVSRecordingRepositorySource` (records another repository source).
"
Class {
	#name : 'MetacelloRepositorySource',
	#superclass : 'Object',
	#instVars : [
		'repositories',
		'versions',
		'pharoVersion'
	],
	#category : 'Metacello-Core',
	#package : 'Metacello-Core'
}

{ #category : 'reading' }
MetacelloRepositorySource >> baselineOf: aProjectName in: aRepository at: aVersion into: aReport ifFound: aBlock [
	"Read BaselineOf<aProjectName> in aRepository (type://owner/name, no version) as aVersion says: at a tag, or as its description is written (see MetacelloDevVersion). Read from the repository I create, with a warning when its packages are in FileTree format. aBlock is given its MetacelloBaselineDefinitions when there is one to read. Never signals: what cannot be read is an error of aReport. aReport gets the problems as error:text: and warning:text:"

	| definitions format |
	[
		definitions := aVersion baselineOf: aProjectName in: aRepository from: self.
		format := aVersion fileFormatIn: aRepository from: self ]
		on: Error
		do: [ :error | ^ aReport error: #repositoryFailure text: aRepository , ': ' , error description ].
	definitions ifNil: [
		^ aReport error: #missingBaseline text: aRepository , ' ' , aVersion printString , ' has no BaselineOf' , aProjectName ].
	format = #filetree ifTrue: [
		aReport warning: #fileTreeFormat text: aRepository , ' ' , aVersion printString , ' is in FileTree format, to deprecate for Tonel' ].
	^ aBlock value: (MetacelloBaselineDefinitions definitions: definitions repository: (aVersion descriptionIn: aRepository))
]

{ #category : 'repositories' }
MetacelloRepositorySource >> patternOf: aDescription ifFound: aBlock [
	"Give aBlock the pattern aDescription names instead of a version: v1.* in github://owner/name:v1.*/src"

	| written |
	written := (aDescription copyAfterLast: $:) copyUpTo: $/.
	(MetacelloSemanticVersionNumber isPattern: written) ifTrue: [ aBlock value: written ]
]

{ #category : 'accessing' }
MetacelloRepositorySource >> pharoVersion [
	"The Pharo version the pharo:// repositories are read from: the script's, given by its resolver, or the image's own"

	^ pharoVersion ifNil: [ pharoVersion := MetacelloPharoVersion image ]
]

{ #category : 'accessing' }
MetacelloRepositorySource >> pharoVersion: aPharoVersion [

	pharoVersion := aPharoVersion
]

{ #category : 'accessing' }
MetacelloRepositorySource >> repositories [
	"Description -> the repository created for it"

	^ repositories ifNil: [ repositories := Dictionary new ]
]

{ #category : 'repositories' }
MetacelloRepositorySource >> repositoryAt: aDescription [
	"The repository aDescription names, created once (see repositoryFor:). Not added to Monticello's repository group: reading registers nothing. A pattern (v1.*) is left out: it names no version of the repository"

	^ self repositories at: aDescription ifAbsentPut: [
		  self repositoryFor: (MetacelloRepositorySpec description: (self withoutPattern: aDescription)) ]
]

{ #category : 'repositories' }
MetacelloRepositorySource >> repositoryFor: aRepositorySpec [
	"The repository aRepositorySpec names, created anew: the one place Metacello creates repositories, to resolve and to load. pharo:// is the repository of my Pharo version (see MetacelloPharoVersion); any other is the platform's"

	aRepositorySpec type = 'pharo' ifTrue: [ ^ self pharoVersion repository ].
	^ MetacelloPlatform current createRepository: aRepositorySpec
]

{ #category : 'reading' }
MetacelloRepositorySource >> repositoryHoldsBaselineOf: aProjectSpec ifFail: aBlock [
	"Whether the repository aProjectSpec names holds its baseline, read as the description is written: at the version or ref it names, or the Pharo version for pharo://. aBlock is given why when the repository cannot be read: then nobody can say the baseline is not there"

	| description |
	description := aProjectSpec repositoryDescriptions first.
	^ [
	  ((MetacelloDevVersion description: description)
		   baselineOf: (aProjectSpec className allButFirst: 'BaselineOf' size)
		   in: description
		   from: self) isNotNil ]
		  on: Error
		  do: [ :error | aBlock value: description , ': ' , error description ]
]

{ #category : 'repositories' }
MetacelloRepositorySource >> repositoryUrlOf: aDescription [
	"Where the repository aDescription names lives, without the version it names: type://owner/name for git, the whole description for a directory (see MCRepository>>projectUrl)"

	^ (self repositoryAt: aDescription) projectUrl
]

{ #category : 'repositories' }
MetacelloRepositorySource >> versionStringOf: aDescription [
	"The version aDescription names after the repository, as written, or nil"

	self patternOf: aDescription ifFound: [ :pattern | ^ pattern ].
	^ (self repositoryAt: aDescription) projectVersion ifNotNil: [ :string | string ifEmpty: [ nil ] ]
]

{ #category : 'accessing' }
MetacelloRepositorySource >> versions [
	"Repository -> the versions it published, as read once"

	^ versions ifNil: [ versions := Dictionary new ]
]

{ #category : 'reading' }
MetacelloRepositorySource >> versionsOf: aRepository ifFail: aBlock [
	"The versions aRepository publishes, each answering name and date (a date may be nil), like git tags. Read once, then remembered. The repository is not ours: whatever it fails with (unknown host, no network) is the value of aBlock with why, and is asked again next time"

	self versions at: aRepository ifPresent: [ :answer | ^ answer ].
	^ self versions
		  at: aRepository
		  put: ([ (self repositoryAt: aRepository) versions asArray ]
				   on: Error
				   do: [ :error | ^ aBlock value: aRepository , ': ' , error description ])
]

{ #category : 'repositories' }
MetacelloRepositorySource >> withoutPattern: aDescription [
	"aDescription without the pattern it names, if any: github://owner/name/src for github://owner/name:v1.*/src"

	self patternOf: aDescription ifFound: [ :pattern | ^ aDescription copyReplaceAll: ':' , pattern with: '' ].
	^ aDescription
]
