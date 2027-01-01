"
I am a clock for tests of Time class >> #clock:. I answer a fixed number of microseconds and advance it by a fixed step after each read.
My milliseconds are separate: when they are set I answer them unchanged, otherwise I answer the real millisecond clock (Time primMillisecondClockValue). Other processes of the image read the clock while a test has me set, so the milliseconds must stay near the real ones.
"
Class {
	#name : 'TimeTestClock',
	#superclass : 'Object',
	#instVars : [
		'microseconds',
		'milliseconds',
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

{ #category : 'instance creation' }
TimeTestClock class >> microseconds: anInteger step: stepInteger milliseconds: millisecondsInteger [
	"Answer a clock like #microseconds:step: that answers millisecondsInteger as its milliseconds."

	^ self new setMicroseconds: anInteger step: stepInteger milliseconds: millisecondsInteger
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
	"Answer the milliseconds that were set, or the real millisecond clock when none were set."

	^ milliseconds ifNil: [ Time primMillisecondClockValue ]
]

{ #category : 'initialization' }
TimeTestClock >> setMicroseconds: anInteger step: stepInteger [

	microseconds := anInteger.
	step := stepInteger
]

{ #category : 'initialization' }
TimeTestClock >> setMicroseconds: anInteger step: stepInteger milliseconds: millisecondsInteger [

	self setMicroseconds: anInteger step: stepInteger.
	milliseconds := millisecondsInteger
]
