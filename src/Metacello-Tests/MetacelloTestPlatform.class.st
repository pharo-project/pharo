"
I am a Metacello platform for tests: I create the repositories I was given for their descriptions, and Monticello's otherwise.
"
Class {
	#name : 'MetacelloTestPlatform',
	#superclass : 'MetacelloPlatform',
	#instVars : [
		'repositories'
	],
	#category : 'Metacello-Tests',
	#package : 'Metacello-Tests'
}

{ #category : 'repositories' }
MetacelloTestPlatform >> createRepository: aRepositorySpec [

	^ repositories at: aRepositorySpec description ifAbsent: [ super createRepository: aRepositorySpec ]
]

{ #category : 'initialization' }
MetacelloTestPlatform >> initialize [

	super initialize.
	repositories := Dictionary new
]

{ #category : 'repositories' }
MetacelloTestPlatform >> repository: aDescription is: aRepository [

	repositories at: aDescription put: aRepository
]
