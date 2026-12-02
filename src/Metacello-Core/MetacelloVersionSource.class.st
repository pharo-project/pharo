"
I am the only reader of repositories, for both resolvers: I create each repository once (repositoryFor:, repositoryAt:), and answer the versions of a repository (each with a name and a date, like a git tag) and the definitions of a baseline (a `MetacelloBaselineDefinitions`). I answer data only: the resolvers run baselines (see `MetacelloMVSGraph`).

`baselineOf:in:at:` takes a project name, a repository (type://owner/name) and a version. The version says how to read: at a tag (`MetacelloSemanticVersionNumber`) or as its description is written (`MetacelloDevVersion`). holdsBaselineOf: answers whether the repository a spec names holds its baseline, to find a project named without a repository (see `MetacelloResolver>>locate:by:ifUnknown:`).

pharoSource: the `MetacelloPharoSource` the pharo:// repositories are read from, given by the resolver (see `MetacelloScriptEngine>>resolver`), or the image's own.
repositories: description -> the repository created for it.

Subclasses: `MetacelloRepositorySource` (asks the repositories I create), `MetacelloMVSRecordedSource` (versions and baselines given up front: replayed from a recording, or written by hand in tests), `MetacelloMVSRecordingSource` (records another source).
"
Class {
	#name : 'MetacelloVersionSource',
	#superclass : 'Object',
	#instVars : [
		'pharoSource',
		'repositories'
	],
	#category : 'Metacello-Core',
	#package : 'Metacello-Core'
}

{ #category : 'reading' }
MetacelloVersionSource >> baselineOf: aProjectName in: aRepository at: aVersion [
	"The MetacelloBaselineDefinitions of BaselineOf<aProjectName> in aRepository (type://owner/name, no version), read as aVersion says: at a tag, or as its description is written (see MetacelloDevVersion). Never signals: what cannot be read becomes a problem of the answer"

	^ self subclassResponsibility
]

{ #category : 'reading' }
MetacelloVersionSource >> holdsBaselineOf: aProjectSpec [
	"Whether the repository aProjectSpec names holds its baseline, read as the description is written: at the version or ref it names, or the Pharo source for pharo://"

	| description |
	description := aProjectSpec repositoryDescriptions first.
	^ (self
		   baselineOf: (aProjectSpec className allButFirst: 'BaselineOf' size)
		   in: description
		   at: (MetacelloDevVersion description: description)) hasBaseline
]

{ #category : 'accessing' }
MetacelloVersionSource >> pharoSource [
	"The Pharo source the pharo:// repositories are read from: the script's, given by its resolver, or the image's own"

	^ pharoSource ifNil: [ pharoSource := MetacelloPharoSource image ]
]

{ #category : 'accessing' }
MetacelloVersionSource >> pharoSource: aPharoSource [

	pharoSource := aPharoSource
]

{ #category : 'accessing' }
MetacelloVersionSource >> repositories [
	"Description -> the repository created for it"

	^ repositories ifNil: [ repositories := Dictionary new ]
]

{ #category : 'repositories' }
MetacelloVersionSource >> repositoryAt: aDescription [
	"The repository aDescription names, created once (see repositoryFor:). Not added to Monticello's repository group: reading registers nothing"

	^ self repositories at: aDescription ifAbsentPut: [ self repositoryFor: (MetacelloRepositorySpec description: aDescription) ]
]

{ #category : 'repositories' }
MetacelloVersionSource >> repositoryFor: aRepositorySpec [
	"The repository aRepositorySpec names, created anew: the one place Metacello creates repositories, to resolve and to load. pharo:// is the repository of my Pharo source (see MetacelloPharoSource); any other is the platform's"

	aRepositorySpec type = 'pharo' ifTrue: [ ^ self pharoSource repository ].
	^ MetacelloPlatform current createRepository: aRepositorySpec
]

{ #category : 'repositories' }
MetacelloVersionSource >> repositoryUrlOf: aDescription [
	"Where the repository aDescription names lives, without the version it names: type://owner/name for git, the whole description for a directory (see MCRepository>>projectUrl)"

	^ (self repositoryAt: aDescription) projectUrl
]

{ #category : 'repositories' }
MetacelloVersionSource >> versionStringOf: aDescription [
	"The version aDescription names after the repository, as written, or nil"

	^ (self repositoryAt: aDescription) projectVersion ifNotNil: [ :string | string ifEmpty: [ nil ] ]
]

{ #category : 'reading' }
MetacelloVersionSource >> versionsOf: aRepository ifFail: aBlock [
	"The versions aRepository publishes, each answering name and date (a date may be nil), like git tags; when they cannot be read, the value of aBlock with why"

	^ self subclassResponsibility
]
