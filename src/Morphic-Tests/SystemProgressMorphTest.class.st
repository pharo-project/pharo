"
I check that a progress bar is redrawn at most once per refresh delay when its job progresses.
"
Class {
	#name : 'SystemProgressMorphTest',
	#superclass : 'TestCase',
	#instVars : [
		'progressMorph',
		'bar',
		'previousRefreshDelay'
	],
	#category : 'Morphic-Tests-Widgets',
	#package : 'Morphic-Tests',
	#tag : 'Widgets'
}

{ #category : 'running' }
SystemProgressMorphTest >> setUp [
	"Listen to the bar with a progress morph of its own, in a world of its own, to not depend on the jobs running in the image"

	super setUp.
	previousRefreshDelay := SystemProgressMorph refreshDelay.
	progressMorph := SystemProgressMorph new.
	WorldMorph new addMorph: progressMorph.
	bar := JobProgressMorph job: (Job block: [ ]).
	bar
		removeDependent: SystemProgressMorph uniqueInstance;
		addDependent: progressMorph
]

{ #category : 'running' }
SystemProgressMorphTest >> tearDown [

	SystemProgressMorph refreshDelay: previousRefreshDelay.
	super tearDown
]

{ #category : 'tests' }
SystemProgressMorphTest >> testProgressChangeDoesNotRefreshBeforeTheDelay [

	| lastRefresh |
	SystemProgressMorph refreshDelay: 60000.
	progressMorph refresh.
	lastRefresh := progressMorph lastRefresh.
	5 milliSeconds wait.

	bar progress: 0.5.
	bar progress: 0.6 label: bar label.

	self assert: progressMorph lastRefresh equals: lastRefresh
]

{ #category : 'tests' }
SystemProgressMorphTest >> testProgressChangeRefreshesAfterTheDelay [

	| lastRefresh |
	SystemProgressMorph refreshDelay: 10.
	progressMorph refresh.
	lastRefresh := progressMorph lastRefresh.
	20 milliSeconds wait.

	bar progress: 0.5.

	self assert: progressMorph lastRefresh > lastRefresh
]
