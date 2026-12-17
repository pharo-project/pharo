"
I test BlockClosure>>#valueWithinMilliseconds:withinHeapLimit:onTimeout:onHeapLimit:

The heap limit is the number of bytes the heap may grow while the block runs, counted from the size of the heap when the evaluation starts. A limit of 0 means that limit is not checked, except when both are 0: then the timeout block is evaluated directly.
"
Class {
	#name : 'BlockClosureValueWithinHeapLimitTest',
	#superclass : 'TestCase',
	#category : 'System-Support-Tests-Base',
	#package : 'System-Support-Tests',
	#tag : 'Base'
}

{ #category : 'helpers' }
BlockClosureValueWithinHeapLimitTest >> evaluate: aBlock withinMilliseconds: timeLimit heapLimit: heapLimit [
	"Answer the value of aBlock, or #timeout or #heapLimit when that limit was reached"

	^ aBlock
		  valueWithinMilliseconds: timeLimit
		  withinHeapLimit: heapLimit
		  onTimeout: [ #timeout ]
		  onHeapLimit: [ #heapLimit ]
]

{ #category : 'helpers' }
BlockClosureValueWithinHeapLimitTest >> growHeap [
	"Retain much more memory than the 50 MB the tests allow. It is bounded, so a missing limit fails the test instead of exhausting the memory."

	| retained |
	retained := OrderedCollection new.
	300 timesRepeat: [ retained add: (ByteArray new: (self megabytes: 1)) ].
	self wait: 100.
	^ retained size
]

{ #category : 'helpers' }
BlockClosureValueWithinHeapLimitTest >> megabytes: anInteger [

	^ anInteger * 1024 * 1024
]

{ #category : 'helpers' }
BlockClosureValueWithinHeapLimitTest >> returnFromBlock [

	self evaluate: [ ^ #returned ] withinMilliseconds: 100 heapLimit: (self megabytes: 500).
	^ #notReturned
]

{ #category : 'running' }
BlockClosureValueWithinHeapLimitTest >> setUp [
	"Give back the free space left by previous tests. Otherwise the blocks would allocate there and the heap would not grow."

	super setUp.
	Smalltalk garbageCollect
]

{ #category : 'tests' }
BlockClosureValueWithinHeapLimitTest >> testAnswersBlockValueWhenWithinLimits [
	"The block waits, so that the watchdog checks the limits several times"

	self
		assert: (self
			 evaluate: [
				 self wait: 100.
				 #done ]
			 withinMilliseconds: 5000
			 heapLimit: (self megabytes: 500))
		equals: #done
]

{ #category : 'tests' }
BlockClosureValueWithinHeapLimitTest >> testErrorInBlockIsPropagated [

	self should: [ self evaluate: [ ZeroDivide signal ] withinMilliseconds: 5000 heapLimit: (self megabytes: 500) ] raise: ZeroDivide
]

{ #category : 'tests' }
BlockClosureValueWithinHeapLimitTest >> testHeapLimit [

	| completed |
	completed := false.
	self
		assert: (self
			 evaluate: [
				 self growHeap.
				 completed := true ]
			 withinMilliseconds: 8000
			 heapLimit: (self megabytes: 50))
		equals: #heapLimit.
	self deny: completed
]

{ #category : 'tests' }
BlockClosureValueWithinHeapLimitTest >> testHeapLimitIsRelativeToCurrentHeapSize [
	"A limit smaller than the heap is not reached by a block that hardly allocates"

	self
		assert: (self
			 evaluate: [
				 self wait: 100.
				 #done ]
			 withinMilliseconds: 5000
			 heapLimit: Smalltalk vm memorySize // 2)
		equals: #done
]

{ #category : 'tests' }
BlockClosureValueWithinHeapLimitTest >> testHeapLimitRunsEnsureBlocks [

	| cleaned |
	cleaned := false.
	self
		assert:
		(self evaluate: [ [ self growHeap ] ensure: [ cleaned := true ] ] withinMilliseconds: 8000 heapLimit: (self megabytes: 50))
		equals: #heapLimit.
	self assert: cleaned
]

{ #category : 'tests' }
BlockClosureValueWithinHeapLimitTest >> testNegativeHeapLimitSignalsError [
	"A negative heap limit is an error, with and without time limit, and the block is not evaluated"

	| evaluated |
	evaluated := false.
	{
		-1.
		(self megabytes: -50) } do: [ :heapLimit |
			#( 0 5000 ) do: [ :timeLimit |
				self should: [ self evaluate: [ evaluated := true ] withinMilliseconds: timeLimit heapLimit: heapLimit ] raise: Error ] ].
	self deny: evaluated
]

{ #category : 'tests' }
BlockClosureValueWithinHeapLimitTest >> testNegativeTimeLimitSignalsError [
	"A negative time limit is an error, with and without heap limit, and the block is not evaluated"

	| evaluated |
	evaluated := false.
	#( -1 -10 -11 -100 ) do: [ :timeLimit |
		{
			0.
			(self megabytes: 500) } do: [ :heapLimit |
			self should: [ self evaluate: [ evaluated := true ] withinMilliseconds: timeLimit heapLimit: heapLimit ] raise: Error ] ].
	self deny: evaluated
]

{ #category : 'tests' }
BlockClosureValueWithinHeapLimitTest >> testNestedInnerTimeout [

	| inner outer |
	outer := self
		         evaluate: [
			         inner := self
				                  evaluate: [
					                  self wait: 3000.
					                  #done ]
				                  withinMilliseconds: 100
				                  heapLimit: (self megabytes: 500).
			         #outerDone ]
		         withinMilliseconds: 5000
		         heapLimit: (self megabytes: 500).
	self assert: inner equals: #timeout.
	self assert: outer equals: #outerDone
]

{ #category : 'tests' }
BlockClosureValueWithinHeapLimitTest >> testNestedOuterHeapLimit [

	| inner outer |
	outer := self
		         evaluate: [ inner := self evaluate: [ self growHeap ] withinMilliseconds: 8000 heapLimit: (self megabytes: 2000) ]
		         withinMilliseconds: 8000
		         heapLimit: (self megabytes: 50).
	self assert: outer equals: #heapLimit.
	self assert: inner isNil
]

{ #category : 'tests' }
BlockClosureValueWithinHeapLimitTest >> testNestedOuterTimeout [

	| inner outer |
	outer := self
		         evaluate: [
			         inner := self
				                  evaluate: [
					                  self wait: 3000.
					                  #done ]
				                  withinMilliseconds: 5000
				                  heapLimit: (self megabytes: 500) ]
		         withinMilliseconds: 100
		         heapLimit: (self megabytes: 500).
	self assert: outer equals: #timeout.
	self assert: inner isNil
]

{ #category : 'tests' }
BlockClosureValueWithinHeapLimitTest >> testNonLocalReturnStopsWatchdog [
	"Once the block is left, its watchdog must not signal into the process that ran it"

	| signalled |
	signalled := false.
	[
		self assert: self returnFromBlock equals: #returned.
		self wait: 300 ]
		on: TimedOut , HeapSpaceOut
		do: [ :e |
			signalled := true.
			e resume ].
	self deny: signalled
]

{ #category : 'tests' }
BlockClosureValueWithinHeapLimitTest >> testTimeLimitShorterThanCheckPeriod [
	"The watchdog must let the block run even when the time limit is only a few milliseconds"

	self assert: (self evaluate: [ #done ] withinMilliseconds: 9 heapLimit: (self megabytes: 500)) equals: #done
]

{ #category : 'tests' }
BlockClosureValueWithinHeapLimitTest >> testTimeout [

	| result time |
	time := [
		        result := self
			                  evaluate: [
				                  self wait: 3000.
				                  #done ]
			                  withinMilliseconds: 100
			                  heapLimit: (self megabytes: 500) ] timeToRun.
	self assert: result equals: #timeout.
	self assert: time >= 100 milliSeconds.
	self assert: time < 3000 milliSeconds
]

{ #category : 'tests' }
BlockClosureValueWithinHeapLimitTest >> testTimeoutOfBusyBlock [

	self assert: (self evaluate: [ [ ] repeat ] withinMilliseconds: 100 heapLimit: (self megabytes: 500)) equals: #timeout
]

{ #category : 'tests' }
BlockClosureValueWithinHeapLimitTest >> testTimeoutRunsEnsureBlocks [

	| cleaned |
	cleaned := false.
	self
		assert:
		(self evaluate: [ [ self wait: 3000 ] ensure: [ cleaned := true ] ] withinMilliseconds: 100 heapLimit: (self megabytes: 500))
		equals: #timeout.
	self assert: cleaned
]

{ #category : 'tests' }
BlockClosureValueWithinHeapLimitTest >> testWithoutHeapLimitAnswersBlockValue [

	self assert: (self evaluate: [ self growHeap ] withinMilliseconds: 8000 heapLimit: 0) equals: 300
]

{ #category : 'tests' }
BlockClosureValueWithinHeapLimitTest >> testWithoutHeapLimitChecksTimeLimit [

	self
		assert: (self
			 evaluate: [
				 self wait: 3000.
				 #done ]
			 withinMilliseconds: 100
			 heapLimit: 0)
		equals: #timeout
]

{ #category : 'tests' }
BlockClosureValueWithinHeapLimitTest >> testWithoutLimitsTimesOutWithoutEvaluatingBlock [

	| evaluated |
	evaluated := false.
	self assert: (self evaluate: [ evaluated := true ] withinMilliseconds: 0 heapLimit: 0) equals: #timeout.
	self deny: evaluated
]

{ #category : 'tests' }
BlockClosureValueWithinHeapLimitTest >> testWithoutTimeLimitAnswersBlockValue [

	self
		assert: (self
			 evaluate: [
				 self wait: 100.
				 #done ]
			 withinMilliseconds: 0
			 heapLimit: (self megabytes: 500))
		equals: #done
]

{ #category : 'tests' }
BlockClosureValueWithinHeapLimitTest >> testWithoutTimeLimitChecksHeapLimit [

	self assert: (self evaluate: [ self growHeap ] withinMilliseconds: 0 heapLimit: (self megabytes: 50)) equals: #heapLimit
]

{ #category : 'helpers' }
BlockClosureValueWithinHeapLimitTest >> wait: milliseconds [

	(Delay forMilliseconds: milliseconds) wait
]
