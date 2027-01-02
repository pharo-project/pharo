"
An EpDeferrerTest is a test class for testing the behavior of OmDeferrer
"
Class {
	#name : 'OmDeferrerTest',
	#superclass : 'TestCase',
	#instVars : [
		'count',
		'deferrer',
		'executed'
	],
	#category : 'Ombu-Tests',
	#package : 'Ombu-Tests'
}

{ #category : 'accessing' }
OmDeferrerTest >> count [

	^ count
]

{ #category : 'accessing' }
OmDeferrerTest >> count: anInteger [

	count := anInteger
]

{ #category : 'accessing' }
OmDeferrerTest >> increase [

	count := count + 1.
	executed ifNotNil: [ executed signal ]
]

{ #category : 'tests' }
OmDeferrerTest >> testExecuteOnceAfterScheduling [

	self count: 0.
	executed := Semaphore new.
	deferrer := OmDeferrer
		send: #increase
		to: self
		after: 50 milliSeconds.

	deferrer schedule.
	self deny: (executed waitTimeoutSeconds: 5).

	self assert: self count equals: 1
]

{ #category : 'tests' }
OmDeferrerTest >> testExecuteWithoutDelay [

	self count: 0.
	executed := Semaphore new.
	deferrer := OmDeferrer
		send: #increase
		to: self
		after: 0 milliSeconds.

	deferrer schedule.

	"Just to document it needs an interruption"
	self assert: self count equals: 0.
	self deny: (executed waitTimeoutSeconds: 5).
	self assert: self count equals: 1
]
