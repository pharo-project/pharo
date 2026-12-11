"
I am where mvs learns about repositories: their versions (each with a name and a date, like a git tag), and, for a version, the definitions of its baseline (a `MetacelloBaselineDefinitions`). I answer data only: `MetacelloMVSGraph` runs baselines in the sandbox.

I read real repositories: I ask the repository Metacello's platform creates for a repository string (Iceberg's when it integrates) for its versions (`MCRepository>>versions`) and for the baseline at a version (`MCRepository>>baselineOf:atVersion:`). Fetching, caching and reading files are the repository's.

Repositories that know no versions (Monticello's) answer none, so nothing of them is ever selected.

Subclasses answer from elsewhere: `MetacelloMVSRecordedRepositorySource` (versions and baselines given up front: replayed from a recording, or written by hand in tests), `MetacelloMVSRecordingRepositorySource` (records another repository source).
"
Class {
	#name : 'MetacelloRepositorySource',
	#superclass : 'Object',
	#instVars : [
		'repositories'
	],
	#category : 'Metacello-Core',
	#package : 'Metacello-Core'
}

{ #category : 'reading' }
MetacelloRepositorySource >> baselineOf: aCandidate [
	"The baseline of the version of aCandidate, as its repository reads it, with a warning when its packages are in FileTree format. Never signals: what cannot be read becomes a problem"

	| findings definitions format |
	findings := MetacelloBaselineDefinitions none.
	[
		definitions := aCandidate baselineFrom: self.
		format := aCandidate fileFormatFrom: self ]
		on: Error
		do: [ :error |
				findings error: #repositoryFailure text: aCandidate repository , ': ' , error description.
				^ findings ].
	definitions ifNil: [
			findings error: #missingBaseline text: aCandidate printString , ' has no BaselineOf' , aCandidate project.
			^ findings ].
	format = #filetree ifTrue: [
		findings warning: #fileTreeFormat text: aCandidate printString , ' is in FileTree format, to deprecate for Tonel' ].
	^ findings
		  setDefinitions: definitions repository: aCandidate repositoryDescription;
		  yourself
]

{ #category : 'initialization' }
MetacelloRepositorySource >> initialize [

	super initialize.
	repositories := Dictionary new
]

{ #category : 'reading' }
MetacelloRepositorySource >> repositoryAt: aRepositoryString [
	"The repository Metacello's platform creates for aRepositoryString, once. Not added to Monticello's repository group: resolving registers nothing"

	^ repositories at: aRepositoryString ifAbsentPut: [
			  MetacelloPlatform current createRepository: ((MetacelloProjectSpec project: MetacelloProject new)
					   repository: aRepositoryString;
					   yourself) repositorySpecs first ]
]

{ #category : 'reading' }
MetacelloRepositorySource >> versionsOf: aRepository ifFail: aBlock [
	"The repository is not ours: whatever it fails with (unknown host, no network) is the value of aBlock with why"

	^ [ (self repositoryAt: aRepository) versions asArray ]
		  on: Error
		  do: [ :error | aBlock value: aRepository , ': ' , error description ]
]
