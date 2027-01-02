"
I am an abstract test case for Morphic tests that open morphs or windows in the world.
I run each test in the Morphic UI process so that the world does not draw or step concurrently with the test.
"
Class {
	#name : 'MorphicTestCase',
	#superclass : 'TestCase',
	#category : 'Morphic-Tests-Base',
	#package : 'Morphic-Tests',
	#tag : 'Base'
}

{ #category : 'testing' }
MorphicTestCase class >> isAbstract [

	^ self == MorphicTestCase
]

{ #category : 'running' }
MorphicTestCase >> run [

	| result |
	self runInUIProcess: [ result := super run ].
	^ result
]

{ #category : 'running' }
MorphicTestCase >> run: aResult [

	| result |
	self runInUIProcess: [ result := super run: aResult ].
	^ result
]

{ #category : 'private' }
MorphicTestCase >> runInUIProcess: aBlock [
	"I run in the Morphic UI process. Otherwise it would draw and step the world concurrently with openInWorld and doOneCycle."

	| uiProcess finished |
	uiProcess := MorphicUIManager uiProcess.
	(uiProcess isNil or: [ uiProcess isTerminated or: [ uiProcess == Processor activeProcess ] ]) ifTrue: [ ^ aBlock value ].

	finished := Semaphore new.
	self currentWorld defer: [ aBlock ensure: [ finished signal ] ].
	finished wait
]
