"
I am a version source that answers what another source answers, and records it as an MetacelloMVSRecordedSource (recorded), to keep as a fixture: tags, dates, failures to read tags, and the baseline definitions of each version read. Only what the resolution asks is recorded.
"
Class {
	#name : 'MetacelloMVSRecordingSource',
	#superclass : 'MetacelloVersionSource',
	#instVars : [
		'source',
		'recorded'
	],
	#category : 'Metacello-MVS',
	#package : 'Metacello-MVS'
}

{ #category : 'reading' }
MetacelloMVSRecordingSource >> baselineOf: aProjectName in: aRepository at: aVersion [

	| baseline |
	baseline := source baselineOf: aProjectName in: aRepository at: aVersion.
	recorded readFrom: (aVersion descriptionIn: aRepository) baseline: baseline.
	^ baseline
]

{ #category : 'reading' }
MetacelloMVSRecordingSource >> pharoSource [

	^ source pharoSource
]

{ #category : 'reading' }
MetacelloMVSRecordingSource >> pharoSource: aPharoSource [

	source pharoSource: aPharoSource
]

{ #category : 'recording' }
MetacelloMVSRecordingSource >> recorded [
	"What the source answered so far, as an MetacelloMVSRecordedSource"

	^ recorded
]

{ #category : 'reading' }
MetacelloMVSRecordingSource >> repositoryAt: aDescription [
	"The repository of the source I record"

	^ source repositoryAt: aDescription
]

{ #category : 'reading' }
MetacelloMVSRecordingSource >> repositoryFor: aRepositorySpec [
	"The repository of the source I record"

	^ source repositoryFor: aRepositorySpec
]

{ #category : 'recording' }
MetacelloMVSRecordingSource >> source: aVersionSource [

	source := aVersionSource.
	recorded := MetacelloMVSRecordedSource new
]

{ #category : 'reading' }
MetacelloMVSRecordingSource >> versionsOf: aRepository ifFail: aBlock [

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
