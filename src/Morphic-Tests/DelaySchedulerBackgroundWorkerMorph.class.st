"
I provide the support to test Pharo Case 13755. Not quite sure how to plug this into the testing framewok.  Currently just run this test manually like this...
    DelaySchedulerBackgroundWorkerMorph new openInWorld

which will FREEZE THE UI when using the following...
  * DelayMillisecondScheduler
  * DelayMicrosecondScheduler

but won't freeze when using  the following...
  * DelayExperimentalSemaphoreScheduler
  * DelayExperimentalSpinScheduler
  * DelayExperimentalCourageousScheduler

Close my instance morphs via halos, or evaluate the following...
    DelaySchedulerBackgroundWorkerMorph allInstances do: #delete.


"
Class {
	#name : 'DelaySchedulerBackgroundWorkerMorph',
	#superclass : 'Morph',
	#instVars : [
		'work',
		'stringMorph',
		'morphDeleted'
	],
	#category : 'Morphic-Tests-Processes',
	#package : 'Morphic-Tests',
	#tag : 'Processes'
}

{ #category : 'submorphs - add/remove' }
DelaySchedulerBackgroundWorkerMorph >> delete [
    morphDeleted := true.
    super delete
]

{ #category : 'initialization' }
DelaySchedulerBackgroundWorkerMorph >> initialize [
    "DelaySchedulerBackgroundWorkerMorph new openInWorld"
    | workerProcess controllerProcess |
    super initialize.
    self extent: (300@50).
    self color: Color red.
    self addMorphBack:  (stringMorph := StringMorph new).
    morphDeleted := false.      "see #delete"

    workerProcess :=
    [     work := 0.
        [   (Delay forMilliseconds: 10) wait.
            work := work + 1.
            morphDeleted.
        ] whileFalse.
    ] newProcess name: 'Background worker'.

    controllerProcess :=
    [     [    workerProcess resume. self color: Color green.
            (Delay forMilliseconds: 10) wait.
            workerProcess suspend. self color: Color red.
				(Delay forMilliseconds: 10) wait.
            morphDeleted.
        ] whileFalse.
    ] newProcess name: 'Controller'.

    controllerProcess resume
]

{ #category : 'stepping' }
DelaySchedulerBackgroundWorkerMorph >> step [
    stringMorph contents: work printString
]

{ #category : 'stepping' }
DelaySchedulerBackgroundWorkerMorph >> stepTime [
    ^ 50
]
