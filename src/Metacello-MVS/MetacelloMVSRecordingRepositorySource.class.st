"
I am a repository source that answers what another source answers, and records it as an MetacelloMVSRecordedRepositorySource (recorded), to keep as a fixture: tags, dates, failures to read tags, and the baseline definitions of each version read. Only what the resolution asks is recorded.
"
Class {
	#name : 'MetacelloMVSRecordingRepositorySource',
	#superclass : 'MetacelloRepositorySource',
	#instVars : [
		'source',
		'recorded'
	],
	#category : 'Metacello-MVS',
	#package : 'Metacello-MVS'
}

{ #category : 'recording' }
MetacelloMVSRecordingRepositorySource >> baselineOf: aCandidate [

	| baseline |
	baseline := source baselineOf: aCandidate.
	recorded readFrom: aCandidate repositoryDescription baseline: baseline.
	^ baseline
]

{ #category : 'recording' }
MetacelloMVSRecordingRepositorySource >> recorded [
	"What the source answered so far, as an MetacelloMVSRecordedRepositorySource"

	^ recorded
]

{ #category : 'recording' }
MetacelloMVSRecordingRepositorySource >> source: aVersionSource [

	source := aVersionSource.
	recorded := MetacelloMVSRecordedRepositorySource new
]

{ #category : 'accessing' }
MetacelloMVSRecordingRepositorySource >> versionsOf: aRepository ifFail: aBlock [

	| answer |
	answer := source versionsOf: aRepository ifFail: [ :text |
			          recorded repository: aRepository failsWith: text.
			          ^ aBlock value: text ].
	recorded
		repository: aRepository versions: (answer collect: [ :each | each name ]);
		repository: aRepository
		dates: ((answer select: [ :each | each date isNotNil ]) collect: [ :each | each name -> each date ]) asDictionary.
	^ answer
]
