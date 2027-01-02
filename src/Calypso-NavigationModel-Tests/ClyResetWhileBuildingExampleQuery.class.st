"
I am an example query for tests. My result is reset by another process as soon as it is built for the first time.

This is what happens when the system is changed during the build: the process that changes it has the higher priority, waits for the guard of the result and continues when the build releases it.
"
Class {
	#name : 'ClyResetWhileBuildingExampleQuery',
	#superclass : 'ClyReturningScopeBasisExampleQuery',
	#instVars : [
		'builtResults'
	],
	#category : 'Calypso-NavigationModel-Tests',
	#package : 'Calypso-NavigationModel-Tests'
}

{ #category : 'execution' }
ClyResetWhileBuildingExampleQuery >> buildResult: aQueryResult [

	super buildResult: aQueryResult.
	builtResults add: aQueryResult.
	builtResults size = 1 ifTrue: [ [ aQueryResult forceLazyRebuild ] forkAt: Processor activePriority + 1 ]
]

{ #category : 'initialization' }
ClyResetWhileBuildingExampleQuery >> initialize [

	super initialize.
	builtResults := OrderedCollection new
]
