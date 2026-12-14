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

{ #category : 'reading' }
MetacelloMVSRecordingRepositorySource >> baselineOf: aProjectName in: aRepository at: aVersion into: aProjectVersion [
	"aProjectVersion is new: after the reading, its findings are the problems of reading the baseline"

	| baseline |
	baseline := source baselineOf: aProjectName in: aRepository at: aVersion into: aProjectVersion.
	recorded readFrom: (aVersion descriptionIn: aRepository) baseline: baseline findings: aProjectVersion findings.
	^ baseline
]

{ #category : 'reading' }
MetacelloMVSRecordingRepositorySource >> pharoVersion [

	^ source pharoVersion
]

{ #category : 'reading' }
MetacelloMVSRecordingRepositorySource >> pharoVersion: aPharoVersion [

	source pharoVersion: aPharoVersion
]

{ #category : 'recording' }
MetacelloMVSRecordingRepositorySource >> recorded [
	"What the source answered so far, as an MetacelloMVSRecordedRepositorySource"

	^ recorded
]

{ #category : 'reading' }
MetacelloMVSRecordingRepositorySource >> repositoryAt: aDescription [
	"The repository of the source I record"

	^ source repositoryAt: aDescription
]

{ #category : 'reading' }
MetacelloMVSRecordingRepositorySource >> repositoryFor: aRepositorySpec [
	"The repository of the source I record"

	^ source repositoryFor: aRepositorySpec
]

{ #category : 'reading' }
MetacelloMVSRecordingRepositorySource >> repositoryHoldsBaselineOf: aProjectSpec ifFail: aBlock [
	"Not recorded: when the baseline is there, it is read afterwards, and that is recorded"

	^ source repositoryHoldsBaselineOf: aProjectSpec ifFail: aBlock
]

{ #category : 'recording' }
MetacelloMVSRecordingRepositorySource >> source: aVersionSource [

	source := aVersionSource.
	recorded := MetacelloMVSRecordedRepositorySource new
]

{ #category : 'reading' }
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
