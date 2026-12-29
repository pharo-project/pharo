"
SUnit tests for monitors
"
Class {
	#name : 'MonitorTest',
	#superclass : 'TestCase',
	#category : 'Kernel-Tests-Processes',
	#package : 'Kernel-Tests',
	#tag : 'Processes'
}

{ #category : 'tests - examples' }
MonitorTest >> testExample1 [
	| producer1 producer2 monitor goal work counter goalReached finished |
	goal := (1 to: 1000) asOrderedCollection.
	work := OrderedCollection new.
	counter := 0.
	goalReached := false.
	finished := Semaphore new.
	monitor := Monitor new.

	producer1 := [ [ monitor
		critical: [ monitor waitUntil: [ counter \\ 5 = 0 ].
			goalReached or: [ work add: (counter := counter + 1) ].
			goalReached := counter >= goal size.
			monitor signal ].
	goalReached ] whileFalse.
	finished signal ].

	producer2 := [ [ monitor
		critical: [ monitor waitWhile: [ counter \\ 5 = 0 ].
			goalReached or: [ work add: (counter := counter + 1) ].
			goalReached := counter >= goal size.
			monitor signal ].
	goalReached ] whileFalse.
	finished signal ].

	producer1 forkAt: Processor userBackgroundPriority.
	producer2 forkAt: Processor userBackgroundPriority.

	finished
		wait;
		wait.
	self assert: goal equals: work
]

{ #category : 'tests - examples' }
MonitorTest >> testExample2 [
	"Here is a second version that does not use a semaphore to inform the
	forking process about termination of both forked processes"

	| producer1 producer2 monitor goal work counter goalReached activeProducers |
	goal := (1 to: 1000) asOrderedCollection.
	work := OrderedCollection new.
	counter := 0.
	goalReached := false.
	activeProducers := 0.
	monitor := Monitor new.

	producer1 := [ monitor critical: [ activeProducers := activeProducers + 1 ].
	[ monitor
		critical: [ monitor waitUntil: [ counter \\ 5 = 0 ].
			goalReached or: [ work add: (counter := counter + 1) ].
			" Transcript show: 'P1  '; show: counter printString; show: '  ';
       show: activeProducers printString; cr."
			goalReached := counter >= goal size.
			monitor signal ].
	goalReached ] whileFalse.
	monitor
		critical: [ activeProducers := activeProducers - 1.
			monitor signal: #finish ] ].

	producer2 := [ monitor critical: [ activeProducers := activeProducers + 1 ].

	[ monitor
		critical: [ monitor waitWhile: [ counter \\ 5 = 0 ].
			goalReached or: [ work add: (counter := counter + 1) ].
			goalReached := counter >= goal size.
			monitor signal ].
	goalReached ] whileFalse.
	monitor
		critical: [ activeProducers := activeProducers - 1.
			monitor signal: #finish ] ].

	producer1 forkAt: Processor userBackgroundPriority.
	producer2 forkAt: Processor userBackgroundPriority.


	monitor critical: [ monitor waitUntil: [ activeProducers = 0 & goalReached ] for: #finish ].

	self assert: goal equals: work
]

{ #category : 'tests' }
MonitorTest >> testNestedCriticalWaitReleasesAndRestoresNesting [

	| monitor ready resumed afterOuter p1 p2 p3 |
	monitor := Monitor new.
	ready := Semaphore new.
	resumed := Semaphore new.
	afterOuter := Semaphore new.
	p1 := [
		monitor critical: [
			monitor critical: [
				ready signal.
				monitor wait.
				resumed signal ] ].
		afterOuter signal ] fork.
	[
		self deny: (ready waitTimeoutMilliseconds: 300).
		p2 := [
			monitor critical: [ monitor signal ] ] fork.
		self deny: (resumed waitTimeoutMilliseconds: 300).
		self deny: (afterOuter waitTimeoutMilliseconds: 300).
		p3 := [
			monitor critical: [ afterOuter signal ] ] fork.
		self deny: (afterOuter waitTimeoutMilliseconds: 300) ]
		ensure: [
			p1 ifNotNil: [ p1 terminate ].
			p2 ifNotNil: [ p2 terminate ].
			p3 ifNotNil: [ p3 terminate ] ]
]

{ #category : 'tests' }
MonitorTest >> testTerminateBlockedEntrantDoesNotStealOwnership [

	| monitor ownerEntered releaseOwner intruderEntered p1 p2 p3 |
	monitor := Monitor new.
	ownerEntered := Semaphore new.
	releaseOwner := Semaphore new.
	intruderEntered := Semaphore new.
	p1 := [
		monitor critical: [
			ownerEntered signal.
			releaseOwner wait ] ] fork.
	[
		self deny: (ownerEntered waitTimeoutMilliseconds: 300).
		p2 := [ monitor critical: [ ] ] fork.
		(Delay forMilliseconds: 15) wait.
		p2 terminate.
		p3 := [ monitor critical: [ intruderEntered signal ] ] fork.
		self assert: (intruderEntered waitTimeoutMilliseconds: 30).
		releaseOwner signal.
		self deny: (intruderEntered waitTimeoutMilliseconds: 300) ]
		ensure: [
			releaseOwner signal.
			p1 ifNotNil: [ p1 terminate ].
			p2 ifNotNil: [ p2 terminate ].
			p3 ifNotNil: [ p3 terminate ] ]
]

{ #category : 'tests' }
MonitorTest >> testTerminateSignaledWaiterForwardsSignalToNextWaiter [

	| monitor w1Ready w2Ready w2Woken w1 w2 |
	monitor := Monitor new.
	w1Ready := Semaphore new.
	w2Ready := Semaphore new.
	w2Woken := Semaphore new.
	w1 := [
		monitor critical: [
			w1Ready signal.
			monitor wait ] ] forkAt: Processor activePriority - 1.
	w2 := [
		monitor critical: [
			w2Ready signal.
			monitor wait.
			w2Woken signal ] ] forkAt: Processor activePriority - 1.
	[
		self deny: (w1Ready waitTimeoutMilliseconds: 300).
		self deny: (w2Ready waitTimeoutMilliseconds: 300).
		(Delay forMilliseconds: 15) wait.
		"Signal w1, then immediately terminate lower-priority w1 before it runs."
		monitor critical: [ monitor signal ].
		w1 terminate.
		self deny: (w2Woken waitTimeoutMilliseconds: 300) ]
		ensure: [
			w1 ifNotNil: [ w1 terminate ].
			w2 ifNotNil: [ w2 terminate ] ].

	w1Ready := Semaphore new.
	w2Ready := Semaphore new.
	w2Woken := Semaphore new.
	w1 := [
		monitor critical: [
			w1Ready signal.
			monitor wait ] ] forkAt: Processor activePriority + 1.
	w2 := [
		monitor critical: [
			w2Ready signal.
			monitor wait.
			w2Woken signal ] ] forkAt: Processor activePriority + 1.
	[
		self deny: (w1Ready waitTimeoutMilliseconds: 300).
		self deny: (w2Ready waitTimeoutMilliseconds: 300).
		"Signal higher-priority w1 (which wakes immediately and blocks re-acquiring mutex), then terminate w1 while holding monitor."
		monitor critical: [
			monitor signal.
			w1 terminate ].
		self deny: (w2Woken waitTimeoutMilliseconds: 300) ]
		ensure: [
			w1 ifNotNil: [ w1 terminate ].
			w2 ifNotNil: [ w2 terminate ] ]
]

{ #category : 'tests' }
MonitorTest >> testTerminateWaiterRightOnMutexReleaseCleansQueue [

	| monitor pEntered readyToWait terminatorDone waiterWoken p terminator waiter |
	monitor := Monitor new.
	pEntered := Semaphore new.
	readyToWait := Semaphore new.
	terminatorDone := Semaphore new.
	waiterWoken := Semaphore new.
	p := [
		monitor critical: [
			pEntered signal.
			readyToWait wait.
			monitor wait ] ] forkAt: Processor activePriority - 1.
	[
		self deny: (pEntered waitTimeoutMilliseconds: 300).
		terminator := [
			monitor critical: [
				p terminate.
				terminatorDone signal ] ] forkAt: Processor activePriority.
		(Delay forMilliseconds: 10) wait.
		readyToWait signal.
		self deny: (terminatorDone waitTimeoutMilliseconds: 300).
		waiter := [
			monitor critical: [
				monitor wait.
				waiterWoken signal ] ] forkAt: Processor activePriority - 1.
		(Delay forMilliseconds: 15) wait.
		monitor critical: [ monitor signal ].
		self deny: (waiterWoken waitTimeoutMilliseconds: 300) ]
		ensure: [
			readyToWait signal.
			p ifNotNil: [ p terminate ].
			terminator ifNotNil: [ terminator terminate ].
			waiter ifNotNil: [ waiter terminate ] ]
]

{ #category : 'tests' }
MonitorTest >> testTerminateWaitingProcessDoesNotCorruptMonitorOrLeakQueue [

	| monitor p1Waiting p2Entered holdP2 intruderEntered p4Waiting p4Woken p1 p2 p3 p4 |
	monitor := Monitor new.
	p1Waiting := Semaphore new.
	p2Entered := Semaphore new.
	holdP2 := Semaphore new.
	intruderEntered := Semaphore new.
	p4Waiting := Semaphore new.
	p4Woken := Semaphore new.
	p1 := [
		monitor critical: [
			p1Waiting signal.
			monitor wait ] ] fork.
	[
		self deny: (p1Waiting waitTimeoutMilliseconds: 300).
		(Delay forMilliseconds: 15) wait.
		p2 := [
			monitor critical: [
				p2Entered signal.
				holdP2 wait ] ] fork.
		self deny: (p2Entered waitTimeoutMilliseconds: 300).
		p1 terminate.
		p3 := [ monitor critical: [ intruderEntered signal ] ] fork.
		self assert: (intruderEntered waitTimeoutMilliseconds: 30).
		holdP2 signal.
		self deny: (intruderEntered waitTimeoutMilliseconds: 300).
		p4 := [
			monitor critical: [
				p4Waiting signal.
				monitor wait.
				p4Woken signal ] ] fork.
		self deny: (p4Waiting waitTimeoutMilliseconds: 300).
		(Delay forMilliseconds: 15) wait.
		monitor critical: [ monitor signal ].
		self deny: (p4Woken waitTimeoutMilliseconds: 300) ]
		ensure: [
			holdP2 signal.
			p1 ifNotNil: [ p1 terminate ].
			p2 ifNotNil: [ p2 terminate ].
			p3 ifNotNil: [ p3 terminate ].
			p4 ifNotNil: [ p4 terminate ] ]
]

{ #category : 'tests' }
MonitorTest >> testTimingPrioritySignalExpiredDoesNotAcquireQueuesMutex [

	| monitor queuesMutex lock entry delay completed helper |
	monitor := Monitor new.
	queuesMutex := monitor instVarNamed: 'queuesMutex'.
	lock := Semaphore new.
	entry := lock -> #waiting.
	completed := false.
	delay := MonitorDelay new
		setDelay: 10
		forSemaphore: lock
		entry: entry.
	queuesMutex wait.
	[
		helper := [
			delay timingPrioritySignalExpired.
			completed := true ] forkAt: Processor activePriority + 1.
		self assert: completed.
		self assert: lock isSignaled.
		self assert: entry value equals: #timedOut ]
		ensure: [
			helper ifNotNil: [ helper terminate ].
			queuesMutex signal ]
]

{ #category : 'tests' }
MonitorTest >> testWaitMaxMilliseconds [
	| monitor |
	monitor := Monitor new.
	monitor critical: [ monitor waitMaxMilliseconds: 10 ]
]

{ #category : 'tests' }
MonitorTest >> testWaitWhileMaxMillisecondsHonorsDeadlineUnderSpuriousSignals [

	| monitor finished waiter notifier |
	monitor := Monitor new.
	finished := Semaphore new.
	waiter := [
		monitor critical: [
			monitor waitWhile: [ true ] maxMilliseconds: 60 ].
		finished signal ] fork.
	notifier := [
		4 timesRepeat: [
			(Delay forMilliseconds: 15) wait.
			monitor critical: [ monitor signal ] ] ] fork.
	[
		self deny: (finished waitTimeoutMilliseconds: 300) ]
		ensure: [
			notifier terminate.
			waiter terminate ]
]
