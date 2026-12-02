"
I am the version source mvs reads real repositories through: I ask the repository the graph gives for a repository string (through its resolver: Iceberg's when it integrates, the Pharo source's for pharo://) for its versions (MCRepository>>versions) and for the baseline at a version (MCRepository>>baselineOf:atVersion:). Fetching, caching and reading files are the repository's.

Repositories that know no versions (Monticello's) answer none, so nothing of them is ever selected.
"
Class {
	#name : 'MetacelloMVSRepositorySource',
	#superclass : 'MetacelloMVSVersionSource',
	#category : 'Metacello-Core',
	#package : 'Metacello-Core'
}

{ #category : 'reading' }
MetacelloMVSRepositorySource >> baselineOf: aCandidate using: aGraph [
	"The baseline of the version of aCandidate, as the repository aGraph gives for it reads it, with a warning when its packages are in FileTree format. Never signals: what cannot be read becomes a problem"

	| findings definitions format |
	findings := MetacelloMVSBaselineDefinitions none.
	[
		definitions := aCandidate baselineFrom: aGraph.
		format := aCandidate fileFormatFrom: aGraph ]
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

{ #category : 'reading' }
MetacelloMVSRepositorySource >> versionsOf: aRepository using: aGraph ifFail: aBlock [
	"The repository is not ours: whatever it fails with (unknown host, no network) is the value of aBlock with why"

	^ [ (aGraph repositoryAt: aRepository) versions asArray ]
		  on: Error
		  do: [ :error | aBlock value: aRepository , ': ' , error description ]
]
