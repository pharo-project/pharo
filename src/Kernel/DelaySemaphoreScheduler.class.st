"
I add multi-producer/single-consumer semaphore based syncronization to the basic scheduler.
"
Class {
	#name : 'DelaySemaphoreScheduler',
	#superclass : 'DelayBasicScheduler',
	#instVars : [
		'readyToSchedule',
		'readyToUnschedule'
	],
	#category : 'Kernel-Delays',
	#package : 'Kernel',
	#tag : 'Delays'
}

{ #category : 'initialization' }
DelaySemaphoreScheduler >> initializeTicker: aDelayTicker suspendedDelaysHeap: aHeap [
	super initializeTicker: aDelayTicker suspendedDelaysHeap: aHeap.
	readyToSchedule := Semaphore new signal.
	readyToUnschedule := Semaphore new signal
]

{ #category : 'initialization' }
DelaySemaphoreScheduler >> schedule: aDelay [
	"This is the front-half of scheduling a delay. For back-half see #scheduleAtTimingPriority"

	| assigned |
	aDelay beingWaitedOn ifTrue: [ ^ self error: 'This Delay has already been scheduled.' ].
	assigned := false.
	readyToSchedule
		consumeForHandoff: [
			delayToStart := aDelay.
			assigned := true.
			timingSemaphore signal ]
		ifNotTransferred: [
			assigned not or: [
				delayToStart == aDelay
					ifTrue: [
						delayToStart := nil.
						true ]
					ifFalse: [ false ] ] ]
]

{ #category : 'initialization' }
DelaySemaphoreScheduler >> scheduleAtTimingPriority [
	"Private! Invoke only from the timing-priority process.
	 This is the back-half of scheduling a delay. For front-half see #schedule:"

	readyToSchedule signal. "But this timingPriority method completes first"
	super 	scheduleAtTimingPriority
]

{ #category : 'initialization' }
DelaySemaphoreScheduler >> unschedule: aDelay [
	| assigned |
	assigned := false.
	readyToUnschedule
		consumeForHandoff: [
			delayToStop := aDelay.
			assigned := true.
			timingSemaphore signal ]
		ifNotTransferred: [
			assigned not or: [
				delayToStop == aDelay
					ifTrue: [
						delayToStop := nil.
						true ]
					ifFalse: [ false ] ] ]
]

{ #category : 'initialization' }
DelaySemaphoreScheduler >> unscheduleAtTimingPriority [
	"Private! Invoke only from the timing-priority process.
	 This is the back-half of scheduling a delay. For front-half see #schedule:"

	readyToUnschedule signal. "But this timingPriority method completes first"
	super 	unscheduleAtTimingPriority
]
