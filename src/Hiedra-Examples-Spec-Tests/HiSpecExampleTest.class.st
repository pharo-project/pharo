Class {
	#name : 'HiSpecExampleTest',
	#superclass : 'TestCase',
	#instVars : [
		'example'
	],
	#category : 'Hiedra-Examples-Spec-Tests',
	#package : 'Hiedra-Examples-Spec-Tests'
}

{ #category : 'running' }
HiSpecExampleTest >> tearDown [

	example ifNotNil: [ example close ].
	super tearDown
]

{ #category : 'tests' }
HiSpecExampleTest >> testHiSpecExamplePresenter [

	example := HiSpecExamplePresenter example60RandomCommits
]
