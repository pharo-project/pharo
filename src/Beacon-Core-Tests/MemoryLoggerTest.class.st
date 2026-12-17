Class {
	#name : 'MemoryLoggerTest',
	#superclass : 'TestCase',
	#category : 'Beacon-Core-Tests-Tests',
	#package : 'Beacon-Core-Tests',
	#tag : 'Tests'
}

{ #category : 'tests' }
MemoryLoggerTest >> testEmittingNonCoreSignalsAreLoggedToo [
	| logger |
	logger := MemoryLogger new.
	logger start. 
	DummySignal new emit.
	self assert: logger entryCount equals: 1
]

{ #category : 'tests' }
MemoryLoggerTest >> testEmittingNonCoreSignalsAreLoggedTooRunDuring [
	| logger |
	logger := MemoryLogger new.
	logger runDuring: [ 
		DummySignal new emit ].
	self assert: logger entryCount equals: 1
]

{ #category : 'tests' }
MemoryLoggerTest >> testEmittingOutsideRunDuringWhenStoppedDoesNotLog [

	| logger |
	logger := MemoryLogger new.
	logger stop.
	logger runDuring: [ 'should be in the log' emit ].
	'Should not be in the log' emit.
	self assert: logger entryCount equals: 1
]

{ #category : 'tests' }
MemoryLoggerTest >> testNewlyCreatedLoggerIsEmpty [

	| logger |
	logger := MemoryLogger new.
	self deny: logger hasEntries.
	
]

{ #category : 'tests' }
MemoryLoggerTest >> testRecordOneSignal [

	| logger |
	logger := MemoryLogger new runDuring: [ StringSignal emit: 'test' ].
	self assert: logger entries size equals: 1.
	self assert: logger entries first message equals: 'test'
]

{ #category : 'tests' }
MemoryLoggerTest >> testRecordTwoSignalsInTheRightOrder [

	| logger |
	logger := MemoryLogger new runDuring: [
			          StringSignal emit: 'test1'.
			          StringSignal emit: 'test2' ].
	self assert: logger entries size equals: 2.
	self assert: logger entries first message equals: 'test1'.
	self assert: logger entries last message equals: 'test2'
]

{ #category : 'tests' }
MemoryLoggerTest >> testRunDuringStopsAtTheEnd [
	| logger |
	logger := MemoryLogger new.
	logger runDuring: [
		self assert: logger isRunning ].
	self assert: logger isRunning not
]

{ #category : 'tests' }
MemoryLoggerTest >> testWhenStoppedALoggerDoesNotLog [
	| logger |
	logger := MemoryLogger new.
	self deny: logger hasEntries.
	logger stop. 
	'Should not be in the log' emit.
	self deny: logger hasEntries
]
