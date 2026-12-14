"
I am a clock for tests of Time class >> #clock:. I answer a fixed number of microseconds and advance it by a fixed step after each read.
"
Class {
	#name : 'TimeTestClock',
	#superclass : 'Object',
	#instVars : [
		'microseconds',
		'step'
	],
	#category : 'System-Time-Tests',
	#package : 'System-Time-Tests'
}

{ #category : 'instance creation' }
TimeTestClock class >> microseconds: anInteger step: stepInteger [
	"Answer a clock that starts at anInteger microseconds and advances by stepInteger microseconds per read."

	^ self new setMicroseconds: anInteger step: stepInteger
]

{ #category : 'accessing' }
TimeTestClock >> microsecondClockValue [
	"Answer the current microseconds, then advance by the step."

	| current |
	current := microseconds.
	microseconds := microseconds + step.
	^ current
]

{ #category : 'accessing' }
TimeTestClock >> millisecondClockValue [
	"Answer the current milliseconds, then advance by the step."

	^ self microsecondClockValue // 1000
]

{ #category : 'initialization' }
TimeTestClock >> setMicroseconds: anInteger step: stepInteger [

	microseconds := anInteger.
	step := stepInteger
]
