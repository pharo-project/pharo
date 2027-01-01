Class {
	#name : 'AbstractWindowManagerTest',
	#superclass : 'TestCase',
	#instVars : [
		'manager'
	],
	#category : 'Morphic-Tests',
	#package : 'Morphic-Tests'
}

{ #category : 'running' }
AbstractWindowManagerTest >> run [

	| result |
	self runInUIProcess: [ result := super run ].
	^ result
]

{ #category : 'running' }
AbstractWindowManagerTest >> run: aResult [

	| result |
	self runInUIProcess: [ result := super run: aResult ].
	^ result
]

{ #category : 'private' }
AbstractWindowManagerTest >> runInUIProcess: aBlock [
	"I run in the Morphic UI process. Otherwise it would draw the native windows of the test while the test opens and closes them, and use the SDL windows the test destroys."

	| uiProcess finished |
	uiProcess := MorphicUIManager uiProcess.
	(uiProcess isNil or: [ uiProcess isTerminated or: [ uiProcess == Processor activeProcess ] ]) ifTrue: [ ^ aBlock value ].

	finished := Semaphore new.
	self currentWorld defer: [ aBlock ensure: [ finished signal ] ].
	finished wait
]

{ #category : 'running' }
AbstractWindowManagerTest >> setUp [

	super setUp.
	manager := MorphicWindowManager new
]

{ #category : 'running' }
AbstractWindowManagerTest >> tearDown [ 

	manager ensureDeleteAll.
	super tearDown

	
]
