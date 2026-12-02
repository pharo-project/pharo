"
I am the version source mvs reads real repositories through: I ask the repository Metacello's platform creates for a repository string (Iceberg's when it integrates) for its versions (MCRepository>>versions) and for the baseline at a version (MCRepository>>baselineOf:atVersion:). Fetching, caching and reading files are the repository's.

Repositories that know no versions (Monticello's) answer none, so nothing of them is ever selected.
"
Class {
	#name : 'MetacelloMVSRepositorySource',
	#superclass : 'MetacelloMVSVersionSource',
	#instVars : [
		'repositories',
		'pharoSource'
	],
	#category : 'Metacello-MVS',
	#package : 'Metacello-MVS'
}

{ #category : 'reading' }
MetacelloMVSRepositorySource >> baselineOf: aCandidate [
	"The baseline of the version of aCandidate, as its repository reads it, with a warning when its packages are in FileTree format. Never signals: what cannot be read becomes a problem"

	| findings definitions format |
	findings := MetacelloMVSBaselineDefinitions none.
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
MetacelloMVSRepositorySource >> initialize [

	super initialize.
	repositories := Dictionary new
]

{ #category : 'accessing' }
MetacelloMVSRepositorySource >> pharoSource [
	"Where the projects written pharo:// are read from (see MetacelloPharoSource): the script's, or else the image's own"

	^ pharoSource ifNil: [ pharoSource := MetacelloPharoSource image ]
]

{ #category : 'accessing' }
MetacelloMVSRepositorySource >> pharoSource: aPharoSource [

	pharoSource := aPharoSource
]

{ #category : 'reading' }
MetacelloMVSRepositorySource >> repositoryAt: aRepositoryString [
	"The repository Metacello's platform creates for aRepositoryString, once. Not added to Monticello's repository group: resolving registers nothing"

	^ repositories at: aRepositoryString ifAbsentPut: [
		  MetacelloPlatform current
			  createRepository: ((MetacelloProjectSpec project: MetacelloProject new)
				   repository: aRepositoryString;
				   yourself) repositorySpecs first
			  pharoSource: self pharoSource ]
]

{ #category : 'reading' }
MetacelloMVSRepositorySource >> versionsOf: aRepository ifFail: aBlock [
	"The repository is not ours: whatever it fails with (unknown host, no network) is the value of aBlock with why"

	^ [ (self repositoryAt: aRepository) versions asArray ]
		  on: Error
		  do: [ :error | aBlock value: aRepository , ': ' , error description ]
]
