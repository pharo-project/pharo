"
This is a specialization of the class Delay that is used for the implementation of the class Monitor.
"
Class {
	#name : 'MonitorDelay',
	#superclass : 'Delay',
	#instVars : [
		'queueEntry'
	],
	#category : 'Kernel-Delays',
	#package : 'Kernel',
	#tag : 'Delays'
}

{ #category : 'instance creation' }
MonitorDelay class >> signalLock: aSemaphore afterMSecs: anInteger entry: anAssociation [
	anInteger < 0 ifTrue: [ self error: 'delay times cannot be negative' ].
	^ (self new
		setDelay: anInteger
		forSemaphore: aSemaphore
		entry: anAssociation)
			schedule;
			yourself
]

{ #category : 'private' }
MonitorDelay >> setDelay: anInteger forSemaphore: aSemaphore entry: anAssociation [
	queueEntry := anAssociation.
	self setDelay: anInteger forSemaphore: aSemaphore
]

{ #category : 'private' }
MonitorDelay >> timingPrioritySignalExpired [
	"The delay time has elapsed; signal the waiting process without acquiring user-level locks at TimingPriority."

	beingWaitedOn := false.
	queueEntry value == #waiting ifTrue: [
		queueEntry value: #timedOut.
		delaySemaphore signal ]
]
