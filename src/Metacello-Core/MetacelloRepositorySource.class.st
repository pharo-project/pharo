"
I am the version source that reads real repositories: I ask the repository I create for a repository string (Iceberg's when it integrates, the Pharo source's for pharo://) for its versions (`MCRepository>>versions`) and for the baseline at a version (the version reads it, see `MetacelloSemanticVersionNumber>>baselineOf:in:from:`). I remember the versions I read, so a repository is asked once. Fetching, caching and reading files are the repository's.

I never signal: the repository is not ours, so what it fails with becomes a problem of the definitions, or the value of the failure block for versions.

Repositories that know no versions (Monticello's) answer none, so nothing of them is ever selected.
"
Class {
	#name : 'MetacelloRepositorySource',
	#superclass : 'MetacelloVersionSource',
	#instVars : [
		'versions'
	],
	#category : 'Metacello-Core',
	#package : 'Metacello-Core'
}

{ #category : 'reading' }
MetacelloRepositorySource >> baselineOf: aProjectName in: aRepository at: aVersion [
	"Read from the repository I create, with a warning when its packages are in FileTree format. Never signals: what cannot be read becomes a problem"

	| findings definitions format |
	findings := MetacelloBaselineDefinitions none.
	[
		definitions := aVersion baselineOf: aProjectName in: aRepository from: self.
		format := aVersion fileFormatIn: aRepository from: self ]
		on: Error
		do: [ :error |
				findings error: #repositoryFailure text: aRepository , ': ' , error description.
				^ findings ].
	definitions ifNil: [
			findings error: #missingBaseline text: aRepository , ' ' , aVersion printString , ' has no BaselineOf' , aProjectName.
			^ findings ].
	format = #filetree ifTrue: [
		findings warning: #fileTreeFormat text: aRepository , ' ' , aVersion printString , ' is in FileTree format, to deprecate for Tonel' ].
	^ findings
		  setDefinitions: definitions repository: (aVersion descriptionIn: aRepository);
		  yourself
]

{ #category : 'accessing' }
MetacelloRepositorySource >> versions [
	"Repository -> the versions it published, as read once"

	^ versions ifNil: [ versions := Dictionary new ]
]

{ #category : 'reading' }
MetacelloRepositorySource >> versionsOf: aRepository ifFail: aBlock [
	"Read once, then remembered. The repository is not ours: whatever it fails with (unknown host, no network) is the value of aBlock with why, and is asked again next time"

	self versions at: aRepository ifPresent: [ :answer | ^ answer ].
	^ self versions
		  at: aRepository
		  put: ([ (self repositoryAt: aRepository) versions asArray ]
				   on: Error
				   do: [ :error | ^ aBlock value: aRepository , ': ' , error description ])
]
