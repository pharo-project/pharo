"
I represent a particular point in time during any given day, e.g. '5:19:45 pm'.
My instances can be compared together < and other operators.

Some interesting class methods are:

- `Time now` which returns the local time. 
- `Time nowUTC` which returns the time without taking into account timezones.

Time instance can handle nanoseconds precision (See the implementation section below).

Here are some unsurprising messages to access time parts.

- `Time now seconds` returns the seconds of the current time.
- `Time now minutes` returns the minutes of the current time.
- `Time now hours` returns the hours of the current time.

If you need a point in time on a particular day, use `DateAndTime`.

For tests and simulations that need a fixed or steerable time, an object can answer the clock in place of the system:
		Time clock: aClock.
It has to understand `#microsecondClockValue` and `#millisecondClockValue`, and `Time clock: nil` brings the system clock back. `Time now`, `DateAndTime now` and the other readings of the time follow it.
The clock is dropped when the image starts, so that the copies of a saved image do not all read the time from the same clock. It stays when the image is only saved in the running image. Set it again after the start if it is still needed.

### Implementation

As shown in `Time class >> #nowUTC` instances of my classes are represented using seconds and nano seconds.
It means in particular that they can represent information with nano second precision. Imagine that you have a device that generate nano precise information, my instance can adequately manage it.  

Now as of December 2023, the primitive used to provide the time from the OS, has a microsecond precision and not a nanoseconds precision.
It means that you can ask a time instance for nano seconds but it will have a precision of microseconds (e.g. you will get microseconds * by 1000).


"
Class {
	#name : 'Time',
	#superclass : 'Magnitude',
	#instVars : [
		'seconds',
		'nanos'
	],
	#classVars : [
		'Clock'
	],
	#pools : [
		'ChronologyConstants'
	],
	#category : 'System-Time',
	#package : 'System-Time'
}

{ #category : 'accessing' }
Time class >> clock [
	"Answer the object that answers the clock in place of the system, or nil when the system clock is read. It is dropped when the image starts, see #clock:."

	^ Clock
]

{ #category : 'accessing' }
Time class >> clock: anObject [
	"Let anObject answer the clock in place of the system. It has to understand #microsecondClockValue and #millisecondClockValue. nil brings the system clock back.
	The clock does not survive an image start: it is dropped by #startUp: when the image resumes, so that the copies of a saved image do not all read the time from the same clock. It does survive a save in the running image."

	Clock := anObject
]

{ #category : 'instance creation' }
Time class >> current [

	^ self now
]

{ #category : 'instance creation' }
Time class >> dateAndTimeFromSeconds: secondCountSinceEpoch [

	| dateAndTime |
	dateAndTime := DateAndTime fromSeconds: secondCountSinceEpoch.
 	^ { dateAndTime asDate .  dateAndTime asTime }
]

{ #category : 'instance creation' }
Time class >> fromSeconds: secondCount [
	"Answer an instance of me that is secondCount number of seconds since midnight."

	| integerSeconds nanos |
	integerSeconds := secondCount truncated.
	nanos := integerSeconds = secondCount
		ifTrue: [ 0 ]
		ifFalse: [ ((secondCount - integerSeconds) * NanosInSecond) asInteger ].
	^ self seconds: integerSeconds nanoSeconds: nanos
]

{ #category : 'instance creation' }
Time class >> fromString: aString [
	| stream time |
	stream := aString readStream.
	time := self readFrom: stream.
	stream skipSeparators.
	stream atEnd ifFalse: [ self error: 'Invalid time string: ' , aString ].
	^ time
]

{ #category : 'instance creation' }
Time class >> hour: hour minute: minute second: second [
	"Answer a Time"

 	^ self hour: hour minute: minute second: second nanoSecond: 0
]

{ #category : 'instance creation' }
Time class >> hour: hour minute: minute second: second  nano: nano [

	| nanoMultiplicative |

	nanoMultiplicative := 1000000000 / (10 ** nano numberOfDigits).

 	^ self hour: hour minute: minute second: second nanoSecond: nano * nanoMultiplicative
]

{ #category : 'instance creation' }
Time class >> hour: hour minute: minute second: second  nanoSecond: nanoCount [
	"Answer a Time - only second precision for now"

	hour >= HoursInDay ifTrue: [ TimeError new signal: ('An hour must be {1} or less' format: {HoursInDay-1})].
	minute >= MinutesInHour ifTrue: [ TimeError new signal: ('A minute must be {1} or less' format: {MinutesInHour-1}) ].
	second >= SecondsInMinute ifTrue: [ TimeError new signal: ('A second must be {1} or less' format: {SecondsInMinute-1}) ].

 	^ self
		seconds: (hour * SecondsInHour) + (minute * SecondsInMinute) + second
		nanoSeconds: nanoCount
]

{ #category : 'class initialization' }
Time class >> initialize [
	"The clock is dropped early in the start-up of the system, before the handlers that read the time and before the command line is handled: priority 90 puts me ahead of the handlers of the default priority."

	SessionManager default registerSystemClassNamed: self name atPriority: 90
]

{ #category : 'primitives' }
Time class >> microsecondClockValue [
	"Answer the number of microseconds since Epoch"

	^ Clock
			ifNil: [ self primUTCMicrosecondsClock ]
			ifNotNil: [ :clock | clock microsecondClockValue ]
]

{ #category : 'accessing' }
Time class >> microsecondsSince: lastTimeInMicroSeconds [
 	"Answer the elapsed time since last recorded in microseconds"

 	^self microsecondClockValue - lastTimeInMicroSeconds
]

{ #category : 'instance creation' }
Time class >> midnight [

	^ self seconds: 0
]

{ #category : 'primitives' }
Time class >> millisecondClockValue [
	"Answer the number of milliseconds since the millisecond clock was last reset or rolled over.
	Answer 0 if the primitive fails."

	^ Clock
			ifNil: [ self primMillisecondClockValue ]
			ifNotNil: [ :clock | clock millisecondClockValue ]
]

{ #category : 'instance creation' }
Time class >> milliseconds: currentTime since: lastTime [
	"Answer the elapsed time since last recorded in milliseconds.
	Compensate for rollover."

	| delta |
	delta := currentTime - lastTime.
	^ delta < 0
		ifTrue: [SmallInteger maxVal + delta]
		ifFalse: [delta]
]

{ #category : 'instance creation' }
Time class >> millisecondsSince: lastTime [
 	"Answer the elapsed time since last recorded in milliseconds.
 	Compensate for rollover."

 	^self milliseconds: self millisecondClockValue since: lastTime
]

{ #category : 'deprecated' }
Time class >> millisecondsToRun: timedBlock [
	"Answer the number of milliseconds timedBlock takes to return its value."
	"This method is deprecated. We do not raise a deprecation warning to avoid annoy people. 
	but we will in the future."
	
	^ timedBlock millisecondsToRun
]

{ #category : 'instance creation' }
Time class >> new [
	"Answer a Time representing midnight"

	^ self midnight
]

{ #category : 'instance creation' }
Time class >> noon [

	^ self seconds: (SecondsInDay / 2)
]

{ #category : 'instance creation' }
Time class >> now [
	"Answer a Time representing the time right now - this is a 24 hour clock."

	^ self nowLocal
]

{ #category : 'instance creation' }
Time class >> nowLocal [
	"Answer the time since midnight in local timezone"

	| microSecondsToday |
	microSecondsToday := self microsecondClockValue.
	^ self
		seconds: microSecondsToday // 1000000 + DateAndTime localTimeZone offset asSeconds \\ SecondsInDay
		nanoSeconds: microSecondsToday \\ 1000000 * 1000
]

{ #category : 'instance creation' }
Time class >> nowUTC [
	"Answer the time since midnight in UTC timezone"

	| microSecondsToday |
	microSecondsToday := self microsecondClockValue \\ MicrosecondsInDay.
	^ self
		seconds: microSecondsToday // 1000000
		nanoSeconds: microSecondsToday \\ 1000000 * 1000
]

{ #category : 'primitives' }
Time class >> primMillisecondClockValue [
	"Answer the number of milliseconds since the millisecond clock was last reset or rolled over.
	Answer 0 if the primitive fails."

	<primitive: 135>
	^ 0
]

{ #category : 'primitives' }
Time class >> primUTCMicrosecondsClock [
	"Answer the number of micro-seconds ellapsed since epoch.
	That is since 00:00 on the morning of January 1, 1901 UTC.
	At least a 60-bit unsigned integer is used internally which is enough for dates up to year 38435.
	Essential. See Object documentation whatIsAPrimitive. "

	<primitive: 240>
	self primitiveFailed
]

{ #category : 'primitives' }
Time class >> primUTCMillisecondsClock [
	"Answer the number of whole milliseconds ellapsed since epoch.
	That is since 00:00 on the morning of January 1, 1901 UTC"

	^self primUTCMicrosecondsClock // 1e3
]

{ #category : 'primitives' }
Time class >> primUTCSecondsClock [
	"Answer the number of whole seconds ellapsed since epoch.
	That is since 00:00 on the morning of January 1, 1901 UTC"

	^self primUTCMicrosecondsClock // 1e6
]

{ #category : 'instance creation' }
Time class >> readFrom: aStream [

	"Read a Time from the stream in the form:
		<hour>:<minute>:<second>.<nseconds> <am/pm>
	<minute>, <second> or <am/pm> may be omitted.  e.g. 1:59:30 pm; 8AM; 15:30"

	| hour minute second ampm nanos power |
	hour := Integer readFrom: aStream.
	minute := second := nanos := 0.
	(aStream peekFor: $:) ifTrue: [
		minute := Integer readFrom: aStream.
		(aStream peekFor: $:) ifTrue: [
			second := Integer readFrom: aStream.
			(aStream peekFor: $.) ifTrue: [
				power := 1.
				[ aStream atEnd not and: [ aStream peek isDigit ] ] whileTrue: [
					nanos := nanos * 10 + aStream next digitValue.
					power := power * 10 ].
				nanos := nanos / power * 1000000000 ] ] ].
	aStream skipSeparators.
	aStream atEnd ifFalse: [
		('APap' includes: aStream peek)
			ifTrue: [
				ampm := aStream next asLowercase.
				(ampm = $p and: [ hour < 12 ]) ifTrue: [ hour := hour + 12 ].
				(ampm = $a and: [ hour = 12 ]) ifTrue: [ hour := 0 ].
				(aStream peekFor: $m) ifFalse: [ aStream peekFor: $M ] ]
			ifFalse: [
				('Z+-' includes: aStream peek) ifFalse: [
					Error new signal: 'Trailing characters after time' ] ] ].

	aStream skipSeparators.
	aStream atEnd ifFalse: [
	    ('Z+-' includes: aStream peek) ifFalse: [
					Error new signal: 'Trailing characters after time' ]].

	^ self
		  hour: hour
		  minute: minute
		  second: second
		  nanoSecond: nanos
]

{ #category : 'instance creation' }
Time class >> seconds: seconds [
	"Answer a Time from midnight."
	TimeError validateSeconds: seconds andNanos: 0.
	^ self basicNew ticks: (Duration seconds: seconds) ticks
]

{ #category : 'instance creation' }
Time class >> seconds: seconds nanoSeconds: nanoCount [
	"Answer a Time from midnight."
	TimeError validateSeconds: seconds andNanos: nanoCount.
	^ self basicNew
		ticks: (Duration seconds: seconds nanoSeconds: nanoCount) ticks
]

{ #category : 'system startup' }
Time class >> startUp: resuming [
	"Drop the clock when the image really starts: it survives the save, so every copy of the image would read the time from it. A save in the running image does not resume, the clock stays. Go on with the inherited behavior, so that the subclasses keep their own #startUp."

	resuming ifTrue: [ Clock := nil ].
	^ super startUp: resuming
]

{ #category : 'accessing' }
Time class >> totalSeconds [
	"Answer the total seconds ellapsed since the epoch: 1 January 1901 00:00 UTC"

	^ self microsecondClockValue // 1e6
]

{ #category : 'comparing' }
Time >> < aTime [

	^ self asDuration < aTime asDuration
]

{ #category : 'comparing' }
Time >> = aTime [

	^ [ self ticks = aTime ticks ]
		on: MessageNotUnderstood do: [false]
]

{ #category : 'adding' }
Time >> addSeconds: nSeconds [
	"Answer a Time that is nSeconds after the receiver."

	^ self class seconds: self asSeconds + nSeconds
]

{ #category : 'adding' }
Time >> addTime: timeAmount [
 	"Answer a Time that is timeInterval after the receiver. timeInterval is an
 	instance of Date or Time."
 	self flag: 'I should most likely be renamed to addDuration:. One cannot add wallclock times'.
 	^ self class seconds: self asSeconds + timeAmount asSeconds
]

{ #category : 'converting' }
Time >> asDate [

	^ Date today
]

{ #category : 'converting' }
Time >> asDateAndTime [

	^ DateAndTime today + self
]

{ #category : 'converting' }
Time >> asDuration [
	"Answer the duration since midnight"

	^ Duration seconds: seconds nanoSeconds: nanos
]

{ #category : 'converting' }
Time >> asMilliSeconds [
	"Answer the number of milliseconds."

 	^ ((seconds * NanosInSecond) + nanos) // (10 raisedToInteger: 6)
]

{ #category : 'converting' }
Time >> asMonth [

	^ self asDateAndTime asMonth
]

{ #category : 'converting' }
Time >> asNanoSeconds [
	"Answer the number of nanoseconds"

 	^ (seconds * NanosInSecond) + nanos
]

{ #category : 'converting' }
Time >> asSeconds [
 	"Answer the number of seconds since midnight of the receiver."

 	^ seconds
]

{ #category : 'converting' }
Time >> asTime [

	^ self
]

{ #category : 'converting' }
Time >> asWeek [

	^ self asDateAndTime asWeek
]

{ #category : 'converting' }
Time >> asYear [

	^ self asDateAndTime asYear
]

{ #category : 'accessing' }
Time >> duration [

	^ Duration zero
]

{ #category : 'comparing' }
Time >> hash [

	^ self ticks hash
]

{ #category : 'printing' }
Time >> hhmm24 [
 	"Return a string of the form 1123 (for 11:23 am), 2154 (for 9:54 pm), of exactly 4 digits"

 	^ String new: 4 streamContents: [ :aStream |
		self hour printOn: aStream base: 10 length: 2 padded: true.
		self minute printOn: aStream base: 10 length: 2 padded: true ]
]

{ #category : 'accessing' }
Time >> hour [
	"Answer a number that represents the number of complete hours in the receiver,
	after the number of complete days has been removed."
	
	^ self hour24
]

{ #category : 'accessing' }
Time >> hour12 [
 	"Answer an <integer> between 1 and 12, inclusive, representing the hour
 	of the day in the 12-hour clock of the local time of the receiver."
	^ self hour24 - 1 \\ 12 + 1
]

{ #category : 'accessing' }
Time >> hour24 [
	"Answer a number that represents the number of complete hours in the receiver,
	after the number of complete days has been removed."

 	^ (seconds rem: SecondsInDay) quo: SecondsInHour
]

{ #category : 'accessing' }
Time >> hours [

	^ self hour
]

{ #category : 'printing' }
Time >> intervalString [
	"Treat the time as a difference.  Give it in hours and minutes with two digits of accuracy."

	^ String streamContents: [ :s |
		self hours > 0 ifTrue: [s print: self hours; nextPutAll: ' hours'].
		self minutes > 0 ifTrue: [s space; print: self minutes; nextPutAll: ' minutes'].
		self seconds > 0 ifTrue: [s space; print: self seconds; nextPutAll: ' seconds'] ]
]

{ #category : 'accessing' }
Time >> meridianAbbreviation [

	^ self hour < 12 ifTrue: ['AM'] ifFalse: ['PM']
]

{ #category : 'accessing' }
Time >> minute [
	"Answer a number that represents the number of complete minutes in the receiver,
	after the number of complete hours has been removed."

	^ (seconds rem: SecondsInHour) quo: SecondsInMinute
]

{ #category : 'accessing' }
Time >> minutes [
	"Answer a number that represents the number of complete minutes in the receiver,
	after the number of complete hours has been removed."
	
	^ (seconds rem: SecondsInHour) quo: SecondsInMinute
]

{ #category : 'deprecated' }
Time >> nanoSecond [
	"Answer a number that represents the number of complete nano seconds in the receiver,
	after the number of complete micro seconds has been removed."
	
	^ nanos
]

{ #category : 'accessing' }
Time >> nanoSeconds [
	"Answer a number that represents the number of complete nano seconds in the receiver,
	after the number of complete micro seconds has been removed."

	^ nanos
]

{ #category : 'printing' }
Time >> print24 [
 	"Return as 8-digit string 'hh:mm:ss', with leading zeros if needed"

 	^ String new: 8 streamContents: [ :aStream |
		self print24: true on: aStream ]
]

{ #category : 'printing' }
Time >> print24: hr24 on: aStream [
 	"Format is 'hh:mm:ss' or 'h:mm:ss am' "

 	| h m s |
	h := self hour. m := self minute. s := self second.
	hr24
		ifTrue: [
			h < 10 ifTrue: [ aStream nextPut: $0 ].
			h printOn: aStream ]
		ifFalse: [
			h > 12
				ifTrue: [ h - 12 printOn: aStream ]
				ifFalse: [
					h < 1
						ifTrue: [ 12 printOn: aStream ]
						ifFalse: [ h printOn: aStream ] ] ].
	aStream nextPutAll: (m < 10 ifTrue: [ ':0' ] ifFalse: [ ':' ]).
	m printOn: aStream.
	aStream nextPutAll: (s < 10 ifTrue: [ ':0' ] ifFalse: [ ':' ]).
	s printOn: aStream.
	hr24 ifFalse: [ aStream nextPutAll: (h < 12 ifTrue: [ ' am' ] ifFalse: [ ' pm' ]) ]
]

{ #category : 'printing' }
Time >> print24: hr24 showSeconds: showSeconds on: aStream [
	"Format is 'hh:mm:ss.nnnnnnnnn' or 'h:mm:ss.nnnnnnnnn am'  or, if showSeconds is false, 'hh:mm' or 'h:mm am'"

	| h m s |
	h := self hour. m := self minute. s := self second.
	hr24
		ifTrue: [
			h < 10 ifTrue: [ aStream nextPut: $0 ].
			h printOn: aStream ]
		ifFalse: [
			h > 12
				ifTrue: [ h - 12 printOn: aStream ]
				ifFalse: [
					h < 1
						ifTrue: [ 12 printOn: aStream ]
						ifFalse: [ h printOn: aStream ] ] ].
	aStream nextPutAll: (m < 10 ifTrue: [ ':0' ] ifFalse: [ ':' ]).
	m printOn: aStream.
	showSeconds
		ifTrue: [
			aStream nextPutAll: (s < 10 ifTrue: [ ':0' ] ifFalse: [ ':' ]).
			s printOn: aStream.
			nanos = 0
				ifFalse: [ | n len |
					n := nanos. len := 9.
					[ n \\ 10 = 0 ] whileTrue: [ n := n / 10. len := len - 1 ].
					aStream nextPut: $..
					n printOn: aStream base: 10 length: len padded: true ] ].
	hr24 ifFalse: [ aStream nextPutAll: (h < 12 ifTrue: [ ' am' ] ifFalse: [ ' pm' ]) ]
]

{ #category : 'printing' }
Time >> printMinutes [
 	"Return as string 'hh:mm pm'  "

 	^ String new: 8 streamContents: [ :aStream |
		self print24: false showSeconds: false on: aStream ]
]

{ #category : 'printing' }
Time >> printOn: aStream [

	self
		print24: false
		showSeconds: (self seconds ~= 0 or: [ self nanoSecond ~= 0 ])
		on: aStream
]

{ #category : 'deprecated' }
Time >> second [
	"Answer a number that represents the number of complete seconds in the receiver,
	after the number of complete minutes has been removed."

 	^ (seconds rem: SecondsInMinute)
]

{ #category : 'accessing' }
Time >> seconds [
	"Answer a number that represents the number of complete seconds in the receiver,
	after the number of complete minutes has been removed."

	^ self second
]

{ #category : 'private' }
Time >> seconds: secondCount [
	"Private - only used by Time class."
	TimeError validateSeconds: secondCount andNanos: 0.
	seconds := secondCount.
	nanos := 0
]

{ #category : 'private' }
Time >> seconds: secondCount nanoSeconds: nanoCount [
	"Private - only used by Time class."
	TimeError validateSeconds: secondCount andNanos: nanoCount.
	seconds := secondCount.
	nanos := nanoCount
]

{ #category : 'storing' }
Time >> storeOn: aStream [

 	aStream print: self printString; nextPutAll: ' asTime'
]

{ #category : 'adding' }
Time >> subtractTime: timeAmount [
	"Answer a Time that is timeInterval before the receiver. timeInterval is
	an instance of Date or Time."

	^ self class seconds: self asSeconds - timeAmount asSeconds
]

{ #category : 'accessing' }
Time >> ticks [
	"Answer an Array: { seconds. nanoSeconds }"

	^ Array with: 0 with: seconds with: nanos
]

{ #category : 'private' }
Time >> ticks: anArray [
	"ticks is an Array: { days. seconds. nanoSeconds }"
	TimeError validateSeconds: (anArray at: 2) andNanos: (anArray at: 3).
	seconds := anArray at: 2.
	nanos := anArray at: 3
]

{ #category : 'accessing' }
Time >> to: anEnd [
	"Answer a Timespan. anEnd must respond to #asDateAndTime"

	^ self asDateAndTime to: anEnd
]
