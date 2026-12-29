"
I inherit delay scheduler system tests 
and run them for the specific combination of...
  scheduler DelaySemaphoreScheduler
  ticker DelayMicrosecondTicker.


"
Class {
	#name : 'DelaySemaphoreSchedulerMicrosecondTickerTest',
	#superclass : 'DelayBasicSchedulerMicrosecondTickerTest',
	#category : 'Kernel-Tests-Delays',
	#package : 'Kernel-Tests',
	#tag : 'Delays'
}

{ #category : 'testing' }
DelaySemaphoreSchedulerMicrosecondTickerTest class >> shouldInheritSelectors [
	^ true
]

{ #category : 'tests' }
DelaySemaphoreSchedulerMicrosecondTickerTest >> classForScheduler [
	^ DelaySemaphoreScheduler
]

{ #category : 'tests' }
DelaySemaphoreSchedulerMicrosecondTickerTest >> testTerminateBlockedScheduleAndUnscheduleWaitersDoesNotInflateSignals [

	| readySema unscheduleSema blockedSchedule blockedUnschedule |
	readySema := scheduler instVarNamed: 'readyToSchedule'.
	unscheduleSema := scheduler instVarNamed: 'readyToUnschedule'.
	readySema wait.
	unscheduleSema wait.
	[
		blockedSchedule := [
			scheduler schedule: (Delay new setDelay: 10 forSemaphore: Semaphore new) ]
			forkAt: Processor activePriority - 1.
		blockedUnschedule := [
			scheduler unschedule: (Delay new setDelay: 10 forSemaphore: Semaphore new) ]
			forkAt: Processor activePriority - 1.
		[ blockedSchedule suspendingList == readySema
			and: [ blockedUnschedule suspendingList == unscheduleSema ] ]
			whileFalse: [ (Delay forMilliseconds: 5) wait ].
		blockedSchedule terminate.
		blockedUnschedule terminate.
		self assert: (readySema instVarNamed: 'excessSignals') equals: 0.
		self assert: (unscheduleSema instVarNamed: 'excessSignals') equals: 0 ]
		ensure: [
			blockedSchedule ifNotNil: [ blockedSchedule terminate ].
			blockedUnschedule ifNotNil: [ blockedUnschedule terminate ].
			readySema signal.
			unscheduleSema signal ]
]

{ #category : 'tests' }
DelaySemaphoreSchedulerMicrosecondTickerTest >> testTerminateCallerAfterAcquiringReadyToScheduleDoesNotDeadlock [

	| readySema victim probe nextDelay scheduled done |
	readySema := scheduler instVarNamed: 'readyToSchedule'.
	readySema wait.
	victim := [
		scheduler schedule: (Delay new setDelay: 10 forSemaphore: Semaphore new) ]
		forkAt: Processor activePriority - 1.
	[ victim suspendingList == readySema ] whileFalse: [ (Delay forMilliseconds: 5) wait ].
	"Hand the readyToSchedule token to victim without letting lower-priority victim run yet, then terminate victim."
	readySema signal.
	victim terminate.

	scheduled := false.
	done := Semaphore new.
	nextDelay := Delay new setDelay: 5 forSemaphore: Semaphore new.
	probe := [
		scheduler schedule: nextDelay.
		scheduled := nextDelay beingWaitedOn.
		done signal ] fork.
	[
		self deny: (done waitTimeoutMilliseconds: 200).
		self assert: scheduled ]
		ensure: [
			victim ifNotNil: [ victim terminate ].
			probe ifNotNil: [ probe terminate ] ]
]

{ #category : 'tests' }
DelaySemaphoreSchedulerMicrosecondTickerTest >> testUnscheduleInactiveDelayDoesNotInflateReadyToUnschedule [

	| inactive followUp readyToUnschedule |
	inactive := Delay new setDelay: 10 forSemaphore: Semaphore new.
	followUp := Delay new setDelay: 5 forSemaphore: Semaphore new.
	readyToUnschedule := scheduler instVarNamed: 'readyToUnschedule'.

	scheduler simulate_vmMilliseconds: 10.
	scheduler unschedule: inactive.
	scheduler schedule: followUp.
	scheduler simulate_vmMilliseconds: 16.

	self assert: (readyToUnschedule instVarNamed: 'excessSignals') equals: 1
]
