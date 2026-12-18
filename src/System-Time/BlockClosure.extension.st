Extension { #name : 'BlockClosure' }

{ #category : '*System-Time' }
BlockClosure >> microsecondsToRun [
	"Answer the number of milliseconds the receiver takes to return its value."

	| initialMicroseconds |
	initialMicroseconds := Time microsecondClockValue.
	self value.
	^ Time microsecondClockValue - initialMicroseconds
]

{ #category : '*System-Time' }
BlockClosure >> millisecondsToRun [
	"Answer the number of milliseconds the receiver takes to return its value."

	^ self microsecondsToRun // 1e3
]

{ #category : '*System-Time' }
BlockClosure >> timeToRun [
	"Answer the duration taken to execute this block."

	^ Duration milliSeconds: self millisecondsToRun
]

{ #category : '*System-Time' }
BlockClosure >> valueWithin: aDuration onTimeout: timeoutBlock [
	"Evaluate the receiver.
	If the evaluation does not complete in less than aDuration evaluate the timeoutBlock instead"

	<debuggerCompleteToSender>
	^ self
		valueWithinMilliseconds: aDuration asMilliSeconds
		onTimeout: timeoutBlock
]

{ #category : '*System-Time' }
BlockClosure >> valueWithinMilliseconds: milliseconds onTimeout: timeoutBlock [
	"Evaluate the receiver.
	If the evaluation does not complete in less than milliseconds evaluate the timeoutBlock instead"
	<debuggerCompleteToSender>

	| theProcess delay watchdog tag |
	milliseconds <= 0 ifTrue: [^ timeoutBlock value ].

	"the block will be executed in the current process"
	theProcess := Processor activeProcess.
	delay := Delay forMilliseconds: milliseconds.
	tag := self.

	"make a watchdog process"
	watchdog := [
		delay wait. 	"wait for timeout or completion"
		theProcess ifNotNil:[ theProcess signalException: (TimedOut new tag: tag)]
	] newProcess.

	"Watchdog needs to run at high priority to do its job (but not at timing priority)"
	watchdog priority: Processor timingPriority-1.

	"catch the timeout signal"
	^ [	watchdog resume.				"start up the watchdog"
		self ensure:[						"evaluate the receiver"
			theProcess := nil.				"it has completed, so ..."
			delay delaySemaphore signal.	"arrange for the watchdog to exit"
		]] on: TimedOut do: [ :e |
			e tag == tag
				ifTrue:[ timeoutBlock value ]
				ifFalse:[ e pass]]
]

{ #category : '*System-Time' }
BlockClosure >> valueWithinMilliseconds: timeLimit withinHeapLimit: heapLimit onTimeout: timeoutBlock onHeapLimit: heapLimitBlock [
	"Evaluate the receiver.
	If it takes longer than timeLimit milliseconds, evaluate timeoutBlock instead.
	If the heap grows by heapLimit bytes or more, evaluate heapLimitBlock instead.
	A limit of 0 is not checked, but if both are 0 evaluate timeoutBlock directly.
	Free space already in the heap does not count as growth."

	<debuggerCompleteToSender>

	| theProcess watchdog tag timeLimitValue heapLimitValue delay defaultDelayPeriod delayPeriod |
	timeLimit < 0 ifTrue: [ ^ self error: 'The time limit must not be negative' ].
	heapLimit < 0 ifTrue: [ ^ self error: 'The heap limit must not be negative' ].
	(timeLimit = 0 and: [ heapLimit = 0 ]) ifTrue: [^ timeoutBlock value ].

	"the block will be executed in the current process"
	theProcess := Processor activeProcess.
	defaultDelayPeriod := 10 "milliseconds".
		
	delayPeriod := timeLimit = 0 
		ifTrue: [ defaultDelayPeriod ]
		ifFalse: [ heapLimit = 0 ifTrue: [ timeLimit ] ifFalse: [ defaultDelayPeriod min: (timeLimit // 10) + 1 ] ].
	
	delay := Delay forMilliseconds: delayPeriod.
	tag := self.
	
	timeLimitValue := timeLimit > 0 ifTrue: [Time millisecondClockValue + timeLimit] ifFalse: [ 0 ].
	heapLimitValue := heapLimit > 0 ifTrue: [Smalltalk vm memorySize + heapLimit ] ifFalse: [ 0 ].

	watchdog := [
		[ theProcess isNotNil ] whileTrue: [
			(timeLimitValue > 0 and: [Time millisecondClockValue >= timeLimitValue])
	            ifTrue: [
			            theProcess ifNotNil: [ theProcess signalException: (TimedOut new tag: tag) ].
			            theProcess := nil ]
	            ifFalse: [
			            (heapLimitValue > 0 and: [Smalltalk vm memorySize >= heapLimitValue])
				            ifTrue: [
						            theProcess ifNotNil: [
								            theProcess signalException: (HeapSpaceOut new tag: tag).
								            theProcess := nil ] ]
				            ifFalse: [ delay wait ] ] ] ] newProcess.
	
	"Watchdog needs to run at high priority to do its job (but not at timing priority)"
	watchdog priority: Processor timingPriority-1.

	"catch the timeout signal"
	^ [	watchdog resume.				"start up the watchdog"
		self ensure:[						"evaluate the receiver"
			theProcess := nil.				"it has completed, so ..."
			delay delaySemaphore signal.	"arrange for the watchdog to exit"
		]] on: TimedOut, HeapSpaceOut do: [ :e |
			e tag == tag
				ifTrue:[ e valueTimeout: timeoutBlock orHeapLimit: heapLimitBlock ]
				ifFalse:[ e pass]]
]
