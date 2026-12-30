"
I am DateAndTime.
I represent a point in time or timestamp as defined by ISO 8601. 
I am a Magnitude. 
I have nanosecond precision.
I am TimeZone aware. 
I have zero duration.

```
DateAndTime now.
DateAndTime now asUTC rounded.
DateAndTime fromString: '1969-07-20T20:17:40.123+02:00'.
DateAndTime fromString: '1969-07-20T20:17:40Z'.
```

My implementation uses three SmallIntegers and a Duration:
-  julianDayNumber - julian day number (starting at midnight UTC rather than noon GMT).
-  seconds - number of seconds since midnight UTC. Always positive, between 0 and 86399.
-  nanos - the number of nanoseconds since the second. Always positive, between 0 and 999999999.
-  offset - duration from UTC.

The offset is used to print the date and time in a local time zone, but the date and time are handled in UTC internally.
The nanosecond attribute is often zero but it defined for full ISO compliance and is suitable for timestamping.

"
Class {
	#name : 'DateAndTime',
	#superclass : 'Magnitude',
	#instVars : [
		'seconds',
		'offset',
		'julianDayNumber',
		'nanos'
	],
	#classVars : [
		'LocalTimeZoneCache'
	],
	#pools : [
		'ChronologyConstants'
	],
	#category : 'System-Time',
	#package : 'System-Time'
}

{ #category : 'private' }
DateAndTime class >> basicYear: year month: month day: day hour: hour minute: minute second: second nanoSecond: nanoCount offset: utcOffset [
	"Return a DateAndTime with the values in the given TimeZone (UTCOffset)"

	| p q r s julianDayNumber localSeconds utcSeconds|

	p := (month - 14) quo: 12.
	q := year + 4800 + p.
	r := month - 2 - (12 * p).
	s := (year + 4900 + p) quo: 100.

	julianDayNumber :=
		((1461 * q) quo: 4) +
			((367 * r) quo: 12) -
			((3 * s) quo: 4) +
			(day - 32075).

	localSeconds :=  hour * 60 + minute * 60 + second.
	utcSeconds := localSeconds - utcOffset asSeconds.

	^self basicNew
		setJdn: julianDayNumber
		seconds: utcSeconds
		nano: nanoCount
		offset: utcOffset;
		yourself
]

{ #category : 'system queries' }
DateAndTime class >> clockPrecision [
	"One nanosecond precision"

	^ Duration seconds: 0 nanoSeconds: 1
]

{ #category : 'instance creation queries' }
DateAndTime class >> current [

	^ self now
]

{ #category : 'instance creation' }
DateAndTime class >> date: aDate time: aTime [

	^ self
		year: aDate year
		month: aDate monthName
		day: aDate dayOfMonth
		hour: aTime hour
		minute: aTime minute
		second: aTime second
		nanoSecond: aTime nanoSecond
		offset: self localOffset
]

{ #category : 'instance creation' }
DateAndTime class >> dosEpoch [
	"Answer a DateAndTime representing the DOS epoch (1 January 1980, midnight UTC)"

	^ self basicNew
		ticks: #(2444240 0 0) offset: Duration zero;
		yourself
]

{ #category : 'instance creation queries' }
DateAndTime class >> epoch [
  "Answer a DateAndTime representing the epoch: 1 January 1901"

  ^ (self julianDayNumber: Epoch) offset: Duration zero
]

{ #category : 'instance creation' }
DateAndTime class >> fromDosTimestamp: anInteger [

	^ (DosTimestamp on: anInteger) asDateAndTime
]

{ #category : 'instance creation' }
DateAndTime class >> fromInternalTime: anInteger [
	"Answer an instance of the receiver with the time represented by anInteger. Pharo internal time is an integer representing time in the local timezone with an epoch of 1 Jan. 1901"

	^ (self fromSeconds: anInteger offset: Duration zero) 
		translateTo: self localOffset
]

{ #category : 'instance creation' }
DateAndTime class >> fromMethodTimestamp: aString [
	"Answer a DateAndTime for the given timestamp read from the changes file."

	^ [ self readFromString: aString ] on: Error do: [ nil ]
]

{ #category : 'instance creation' }
DateAndTime class >> fromSeconds: secondsSinceEpochUTC [
	"Answer a DateAndTime since the epoch: 1 January 1901 for the seconds in UTC time"
	^ self fromSeconds: secondsSinceEpochUTC offset: self localOffset
]

{ #category : 'instance creation' }
DateAndTime class >> fromSeconds: utcSecondsSinceEpoch offset: aUTCOffset [
	"Answer a DateAndTime since the epoch: 1 January 1901 for the given timeZone"

	| integerSeconds nanos |
	integerSeconds := utcSecondsSinceEpoch truncated.
	nanos := integerSeconds = utcSecondsSinceEpoch
		ifTrue: [ 0 ]
		ifFalse: [ ((utcSecondsSinceEpoch - integerSeconds) * NanosInSecond) asInteger ].
	^ self basicNew ticks: {Epoch . integerSeconds . nanos} offset: aUTCOffset asDuration
]

{ #category : 'input' }
DateAndTime class >> fromString: aString [
	^ self readFrom: aString readStream
]

{ #category : 'instance creation' }
DateAndTime class >> fromUnixTime: anInteger [
	^ self fromSeconds: anInteger + 2177452800 "unix epoch constant"
]

{ #category : 'instance creation' }
DateAndTime class >> fuzzyReadFrom: aStream [
	| bc yearDigits year month day hour minute second nanos offset buffer readDigits |

	readDigits := [
		String streamContents: [ :out |
			[ aStream atEnd not and: [ aStream peek isDigit ] ]
				whileTrue: [ out nextPut: aStream next ] ] ].

	aStream skipSeparators.
	bc := (aStream peekFor: $-)
		ifTrue: [ -1 ]
		ifFalse: [
			aStream peekFor: $+.
			1 ].
	yearDigits := readDigits value.
	yearDigits ifEmpty: [ DateError signal: 'Invalid DateAndTime year' ].
	year := yearDigits asInteger * bc.
	month := (aStream peekFor: $-)
		ifTrue: [
			(readDigits value ifEmpty: [
				DateError signal: 'Invalid DateAndTime month' ]) asInteger ]
		ifFalse: [ 1 ].
	day := (aStream peekFor: $-)
		ifTrue: [
			(readDigits value ifEmpty: [
				DateError signal: 'Invalid DateAndTime day' ]) asInteger ]
		ifFalse: [ 1 ].

	hour := minute := second := nanos := 0.
	((aStream peekFor: $T) or: [ aStream peekFor: $t ])
		ifFalse: [ aStream skipSeparators ].
	(aStream atEnd not and: [ aStream peek isDigit ]) ifTrue: [
		hour := readDigits value asInteger.
		(aStream peekFor: $:) ifTrue: [
			minute := (readDigits value ifEmpty: [ '0' ]) asInteger.
			(aStream peekFor: $:) ifTrue: [
				second := (readDigits value ifEmpty: [ '0' ]) asInteger ] ].
		buffer := '000000000' copy.
		((aStream peekFor: $.) or: [ aStream peekFor: $, ]) ifTrue: [
			| nanoCount |
			nanoCount := 0.
			[ aStream atEnd not and: [ aStream peek isDigit ] ] whileTrue: [
				| digit |
				digit := aStream next.
				nanoCount < 9 ifTrue: [
					nanoCount := nanoCount + 1.
					buffer at: nanoCount put: digit ] ] ].
		nanos := buffer asInteger ].

	aStream skipSeparators.
	offset := ((aStream peekFor: $Z) or: [ aStream peekFor: $z ])
		ifTrue: [ Duration zero ]
		ifFalse: [
			(aStream atEnd not and: [ '+-' includes: aStream peek ])
				ifTrue: [
					| offsetSign offsetDigits offHour offMin offSec |
					offsetSign := aStream next = $- ifTrue: [ -1 ] ifFalse: [ 1 ].
					offsetDigits := readDigits value.
					offsetDigits size = 6
						ifTrue: [
							offHour := (offsetDigits first: 2) asInteger.
							offMin := (offsetDigits copyFrom: 3 to: 4) asInteger.
							offSec := (offsetDigits last: 2) asInteger ]
						ifFalse: [
							offsetDigits size = 4
								ifTrue: [
									offHour := (offsetDigits first: 2) asInteger.
									offMin := (offsetDigits last: 2) asInteger ]
								ifFalse: [
									offHour := (offsetDigits ifEmpty: [ '0' ]) asInteger.
									offMin := (aStream peekFor: $:)
										ifTrue: [ (readDigits value ifEmpty: [ '0' ]) asInteger ]
										ifFalse: [ 0 ] ].
							offSec := (aStream peekFor: $:)
								ifTrue: [ (readDigits value ifEmpty: [ '0' ]) asInteger ]
								ifFalse: [ 0 ] ].
					Duration seconds: offsetSign * ((offHour * 3600) + (offMin * 60) + offSec) ]
				ifFalse: [ Duration zero ] ].

	^ self
		year: year
		month: month
		day: day
		hour: hour
		minute: minute
		second: second
		nanoSecond: nanos
		offset: offset
]

{ #category : 'instance creation' }
DateAndTime class >> julianDayNumber: aJulianDayNumber [

	^ self basicNew
		ticks: aJulianDayNumber days ticks offset: Duration new;
		yourself
]

{ #category : 'instance creation' }
DateAndTime class >> julianDayNumber: aJulianDayNumber offset: aTimeZoneOffset [
	"Return a DateAndTime at midnight local time at the given julian day"
	| ticks |
	"create a ticks representation in UTC, take the given julian day in local time"
	ticks := aJulianDayNumber days ticks.
	ticks at: 2 put: aTimeZoneOffset asSeconds negated.

	^ self basicNew
		ticks: ticks offset: aTimeZoneOffset;
		yourself
]

{ #category : 'system queries' }
DateAndTime class >> localOffset [
	"Answer the duration we are offset from UTC"

	^ self localTimeZone offset
]

{ #category : 'time zones' }
DateAndTime class >> localTimeZone [
	"Answer the local time zone"

	^ LocalTimeZoneCache ifNil: [ LocalTimeZoneCache := TimeZone local ]
]

{ #category : 'time zones' }
DateAndTime class >> localTimeZone: aTimeZone [
	"Set the local time zone"

	"
	DateAndTime localTimeZone: (TimeZone offset:  0 hours name: 'Universal Time' abbreviation: 'UTC').
	DateAndTime localTimeZone: (TimeZone offset: -8 hours name: 'Pacific Standard Time' abbreviation: 'PST').
	"

	LocalTimeZoneCache := aTimeZone
]

{ #category : 'instance creation' }
DateAndTime class >> midnight [

	^ self now midnight
]

{ #category : 'instance creation' }
DateAndTime class >> new [
	"Answer a DateAndTime representing the epoch: 1 January 1901"

	^ self epoch offset: self localOffset
]

{ #category : 'instance creation' }
DateAndTime class >> noon [

	^ self now noon
]

{ #category : 'instance creation' }
DateAndTime class >> now [
	"Answer the current date and time expressed in local time.
	[ 10000 timesRepeat: [ self now. ] ] timeToRun / 10000.0 . "

	| nanoTicks |
	nanoTicks := Time microsecondClockValue * 1000.
	^ self basicNew
		  setJdn: Epoch
		  seconds: 0
		  nano: nanoTicks
		  offset: self localOffset
]

{ #category : 'instance creation' }
DateAndTime class >> readFrom: aStream [
	"Parse and return a new DateAndTime instance from stream,
	as a Date, an optional Time and an optional TimeZone offset.
	The time defaults to midnight, the timezone to the local offset"
	"self readFrom: '2013-03-04T23:47:52.876+01:00' readStream"

	^self readFrom: aStream defaultOffset: self localOffset
]

{ #category : 'instance creation' }
DateAndTime class >> readFrom: aStream defaultOffset: defaultOffset [
	"Parse and return a new DateAndTime instance from stream,
	as a Date, an optional Time and an optional TimeZone offset.
	The time defaults to midnight, the timezone to defaultOffset"
	"self readFrom: '2013-03-04T23:47:52.876+01:00' readStream"

	| date time offset |
	date := (DateParser readingFrom: aStream pattern: 'y-mm-dd')
		        continueAfterParsing;
		        parse.
	[ aStream atEnd or: [ '0123456789Z+-' includes: aStream peek ] ]
		whileFalse: [ aStream next ].
  	('0123456789' includes: aStream peek)
		ifTrue: [ time := Time readFrom: aStream ]
		ifFalse: [ time := Time midnight ].
	aStream skipSeparators.
	offset := self readTimezoneOffsetFrom: aStream default: defaultOffset.
	^ self
		year: date year
		month: date monthIndex
		day: date dayOfMonth
		hour: time hour
		minute: time minute
		second: time second
		nanoSecond: time nanoSecond
		offset: offset
]

{ #category : 'private' }
DateAndTime class >> readOptionalSeparatorFrom: stream [
	"Read an optional separator (non decimal digit) from stream and return it.
	Return nil if nothing was read"

	| isDigit |
	stream atEnd
		ifTrue: [ ^ nil ].
	isDigit := '0123456789' includes: stream peek.
	(isDigit or: [ ':' includes: stream peek ])
		ifFalse: [ ^ nil ].
	isDigit
		ifFalse: [ stream next ]
]

{ #category : 'instance creation' }
DateAndTime class >> readSeparateDateAndTimeFrom: stream [
	"Read a separate Date and Time from stream to instanciate the receiver.
	See also #printSeparateDateAndTimeOn:"

	| date time |
	stream skipSeparators.
	date := (DateParser readingFrom: stream pattern: 'yyyy-mm-dd')
		        continueAfterParsing;
		        parse.
	stream skipSeparators.
	time := Time readFrom: stream.
	^ self
		date: date
		time: time
]

{ #category : 'instance creation' }
DateAndTime class >> readTimezoneOffsetFrom: stream [
	"Read and return an optional timezone offset in the form of
	[+|-]hh[[separator]mm[[separator]ss]] or Z from stream as a duration.
	If there is no offset, return the local offset, a Duration."

	^self readTimezoneOffsetFrom: stream default: self localOffset
]

{ #category : 'instance creation' }
DateAndTime class >> readTimezoneOffsetFrom: stream default: defaultOffset [
	"Read and return an optional timezone offset in the form of
	[+|-]hh[[separator]mm[[separator]ss]] or Z from stream as a duration.
	If there is no offset, return the defaultOffset, a Duration."

	| sign hour minute second |
	(stream peekFor: $Z) ifTrue: [ ^ Duration zero ].
	hour := minute := second := 0.
	^ ('+-' includes: stream peek)
		ifTrue: [
			sign := stream next = $- ifTrue: [ -1 ] ifFalse: [ 1 ].
			hour := self readTwoDigitIntegerFrom: stream.
			(self readOptionalSeparatorFrom: stream)
				ifNotNil: [
					minute := self readTwoDigitIntegerFrom: stream.
					(self readOptionalSeparatorFrom: stream)
						ifNotNil: [
							second := Integer readFrom: stream ] ].
			Duration seconds: sign * ((hour * 3600) + (minute * 60) + second) ]
		ifFalse: [ defaultOffset ]
]

{ #category : 'instance creation' }
DateAndTime class >> readTwoDigitIntegerFrom: stream [
	"Parse and return a decimal number of 2 digits from stream.
	Fail if that is not possible"

	| integer |
	integer := 0.
	2 timesRepeat: [ | char |
		char := stream next.
		('0123456789' includes: char) ifFalse: [ self error: 'Decimal digit expected' ].
		integer := (integer * 10) + char digitValue ].
	^ integer
]

{ #category : 'instance creation' }
DateAndTime class >> today [

	^ self midnight
]

{ #category : 'instance creation' }
DateAndTime class >> tomorrow [

	^ self today asDate next asDateAndTime
]

{ #category : 'instance creation queries' }
DateAndTime class >> unixEpoch [
	"Answer a DateAndTime representing the Unix epoch (1 January 1970, midnight UTC)"
	^ self basicNew
		ticks: #(2440588 0 0) offset: Duration zero;
		yourself
]

{ #category : 'instance creation' }
DateAndTime class >> year: year day: dayOfYear [
	"Return a DateAndTime"

	^ self
		year: year
		day: dayOfYear
		hour: 0
		minute: 0
		second: 0
]

{ #category : 'instance creation' }
DateAndTime class >> year: year day: dayOfYear hour: hour minute: minute second: second [

	^ self
		year: year
		day: dayOfYear
		hour: hour
		minute: minute
		second: second
		offset: self localOffset
]

{ #category : 'instance creation' }
DateAndTime class >> year: year day: dayOfYear hour: hour minute: minute second: second offset: offset [
	"Return a DataAndTime"

	| y d |
	y := self
		year: year
		month: 1
		day: 1
		hour: hour
		minute: minute
		second: second
		nanoSecond: 0
		offset: offset.
	d := Duration days: (dayOfYear - 1).
	^ y + d
]

{ #category : 'clock provider' }
DateAndTime class >> year: aYearInteger month: aMonthNumber [
    "Return a date starting the first day of the month"

    ^ self
        year: aYearInteger
        month: aMonthNumber
        day: 1
        hour: 0
        minute: 0
]

{ #category : 'instance creation' }
DateAndTime class >> year: year month: month day: day [
	"Return a DateAndTime, midnight local time"
	^ self
		year: year
		month: month
		day: day
		hour: 0
		minute: 0
]

{ #category : 'instance creation' }
DateAndTime class >> year: year month: month day: day hour: hour minute: minute [
	"Return a DateAndTime"

	^ self
 		year: year
 		month: month
 		day: day
 		hour: hour
		minute: minute
		second: 0
]

{ #category : 'instance creation' }
DateAndTime class >> year: year month: month day: day hour: hour minute: minute offset: anOffset [
	"Return a DateAndTime"

	^ self
 		year: year
 		month: month
 		day: day
 		hour: hour
		minute: minute
		second: 0
		offset: anOffset
]

{ #category : 'instance creation' }
DateAndTime class >> year: year month: month day: day hour: hour minute: minute second: second [
	"Return a DateAndTime"

	^ self
		year: year
		month: month
		day: day
		hour: hour
		minute: minute
		second: second
		offset: self localOffset
]

{ #category : 'instance creation' }
DateAndTime class >> year: year month: month day: day hour: hour minute: minute second: second nanoSecond: nanoCount offset: utcOffset [
	"Return a DateAndTime with the values in the given TimeZone (UTCOffset)"

	| monthIndex daysInMonth p q r s julianDayNumber localSeconds utcSeconds|

	monthIndex := month isInteger ifTrue: [ month ] ifFalse: [ Month indexOfMonth: month ].
	(monthIndex between: 1 and: 12) ifFalse: [ DateError signal: 'There is no ', monthIndex printString, 'th month' ].
	daysInMonth := Month
		daysInMonth: monthIndex
		forYear: year.
	day < 1 ifTrue: [ DateError signal: 'day may not be zero or negative' ].
	day > daysInMonth ifTrue: [ DateError signal: 'day is after month ends' ].

	p := (monthIndex - 14) quo: 12.
	q := year + 4800 + p.
	r := monthIndex - 2 - (12 * p).
	s := (year + 4900 + p) quo: 100.

	julianDayNumber :=
		((1461 * q) quo: 4) +
			((367 * r) quo: 12) -
			((3 * s) quo: 4) +
			(day - 32075).

	localSeconds :=  hour * 60 + minute * 60 + second.
	utcSeconds := localSeconds - utcOffset asSeconds.

	^self basicNew
		setJdn: julianDayNumber
		seconds: utcSeconds
		nano: nanoCount
		offset: utcOffset;
		yourself
]

{ #category : 'instance creation' }
DateAndTime class >> year: year month: month day: day hour: hour minute: minute second: second offset: offset [

	^ self
		year: year
		month: month
		day: day
		hour: hour
		minute: minute
		second: second
		nanoSecond: 0
		offset: offset
]

{ #category : 'instance creation' }
DateAndTime class >> year: year month: month day: day offset: anOffset [
	"Return a DateAndTime, midnight in the timezone with the given offset"
	^ self
		year: year
		month: month
		day: day
		hour: 0
		minute: 0
		offset: anOffset
]

{ #category : 'instance creation' }
DateAndTime class >> yesterday [

	^ self today asDate previous asDateAndTime
]

{ #category : 'arithmetic' }
DateAndTime >> + operand [
	"operand conforms to protocol Duration"

	| durationTicks |
	durationTicks := operand asDuration ticks.
	^ self class basicNew
		setJdn: julianDayNumber + durationTicks first
			seconds: seconds + durationTicks second
			nano: nanos + durationTicks third
			offset: self offset;
		yourself
]

{ #category : 'arithmetic' }
DateAndTime >> - operand [
	"operand conforms to protocol DateAndTime or protocol Duration"

	^ operand subtractReceiverToDateAndTime: self 
	
	"^ (operand respondsTo: #asDateAndTime)
		  ifTrue: [
				  | other |
				  other := operand asDateAndTime.
				  Duration
					  seconds: SecondsInDay * (julianDayNumber - other julianDayNumberUTC) + (seconds - other secondsSinceMidnightUTC)
					  nanoSeconds: nanos - other nanoSecond ]
		  ifFalse: [ self + operand negated ]"
]

{ #category : 'comparing' }
DateAndTime >> < comparand [
	"comparand conforms to protocol DateAndTime,
	or can be converted into something that conforms."

	| other |
	other := comparand asDateAndTime.
	^ julianDayNumber = other julianDayNumberUTC
		ifTrue: [
			seconds = other secondsSinceMidnightUTC
				ifTrue: [ nanos < other nanoSecond ]
				ifFalse: [ seconds < other secondsSinceMidnightUTC ] ]
		ifFalse: [ julianDayNumber < other julianDayNumberUTC ]
]

{ #category : 'comparing' }
DateAndTime >> = other [
	self == other ifTrue: [ ^ true ].
	(self species = other species) ifFalse: [ ^ false ].
	^ self hasEqualTicks: other
]

{ #category : 'converting' }
DateAndTime >> asDate [
    "Convert the receiver in a date object."
    "(DateAndTime fromString: '2019-08-17T13:33:00+02:00') asDate printString >>> (Date newDay: 17 month: 8 year: 2019) printString"
    ^ Date starting: self
]

{ #category : 'converting' }
DateAndTime >> asDateAndTime [

	^ self
]

{ #category : 'converting' }
DateAndTime >> asDosTimestamp [

	^ (DosTimestamp fromDateAndTime: self) value
]

{ #category : 'converting' }
DateAndTime >> asDuration [
	"Answer the duration since midnight."

	^ Duration seconds: self secondsSinceMidnightLocalTime nanoSeconds: nanos
]

{ #category : 'converting' }
DateAndTime >> asFileNameCompatibleString [
	| stream |
	stream := String new writeStream.
	self printYMDOn: stream.
	stream << '.'.
	self printHMSWithDashesOn: stream.
	^ stream contents
]

{ #category : 'converting' }
DateAndTime >> asLocal [

	^ (self offset = self class localOffset)
		ifTrue: [self]
		ifFalse: [self offset: self class localOffset]
]

{ #category : 'converting' }
DateAndTime >> asMonth [

	^ Month starting: self
]

{ #category : 'converting' }
DateAndTime >> asNanoSeconds [
	"Answer the number of nanoseconds since midnight"

	"The current implementation is faster than 
		^ (self hours * SecondsInHour * NanosInSecond) + (self minutes * SecondsInMinute * NanosInSecond) + nanos
		263,638,393 iterations in 5 seconds. 52727678.600 per second
		
		^ self asDuration asNanoSeconds 
			273,990,397 iterations in 5 seconds 3 milliseconds. 54765220.268 per second 
		
		current implementation: 
			844,369,613 iterations in 5 seconds 2 milliseconds. 168806400.040 per second
		"
	
	^ (self localSeconds * NanosInSecond) + nanos
]

{ #category : 'converting' }
DateAndTime >> asSeconds [
 	"Return the number of seconds since the epoch"

 	^ (self - (self class epoch)) asSeconds
]

{ #category : 'converting' }
DateAndTime >> asTime [

	^ Time seconds: self secondsSinceMidnightLocalTime nanoSeconds: nanos
]

{ #category : 'converting' }
DateAndTime >> asTimeUTC [

	^ Time seconds: self secondsSinceMidnightUTC nanoSeconds: nanos
]

{ #category : 'converting' }
DateAndTime >> asUTC [

	^ offset isZero
		ifTrue: [ self ]
		ifFalse: [ self offset: Duration zero ]
]

{ #category : 'converting' }
DateAndTime >> asUnixTime [
	"answer number of seconds since unix epoch (midnight Jan 1, 1970, UTC)"
	^((self offset: Duration zero) - self class unixEpoch) asSeconds
]

{ #category : 'converting' }
DateAndTime >> asWeek [

	^ Week starting: self
]

{ #category : 'converting' }
DateAndTime >> asYear [

	^ Year starting: self
]

{ #category : 'accessing' }
DateAndTime >> day [

 	^ self dayOfYear
]

{ #category : 'accessing' }
DateAndTime >> dayMonthYearDo: aBlock [
	"Return the value of executing block with the Gregorian Calender day, month and year as arguments,
	as computed from my Julian Day Number, julianDayNumber.
	See http://en.wikipedia.org/wiki/Julian_date#Gregorian_calendar_from_Julian_day_number

    A short Description for the Constants used below:
    - 400 years span 146097 days in gregorian calendar.
    - 100 years span 36524 days, except every 400 years.
    - 4 years span 1461 days, except every 100 years.
    - 1 year spans 365 days, except every four years
    "

	| l n i j monthDay month fullYear |
	l := self julianDayNumber + 68569.
	n := 4 * l // 146097.
	l := l - (146097 * n + 3 // 4).
	i := 4000 * (l + 1) // 1461001.
	l := l - (1461 * i // 4) + 31.
	j := 80 * l // 2447.
	monthDay := l - (2447 * j // 80).
	l := j // 11.
	month := j + 2 - (12 * l).
	fullYear := 100 * (n - 49) + i + l.

	^ aBlock
		value: monthDay
		value: month
		value: fullYear
]

{ #category : 'accessing' }
DateAndTime >> dayOfMonth [
	"Answer which day of the month is represented by the receiver."

	^ self dayMonthYearDo: [ :d :m :y | d ]
]

{ #category : 'accessing' }
DateAndTime >> dayOfWeek [
	"Sunday=1, ... , Saturday=7"

	^ (self julianDayNumber + 1 rem: 7) + 1
]

{ #category : 'accessing' }
DateAndTime >> dayOfWeekAbbreviation [

	^ self dayOfWeekName copyFrom: 1 to: 3
]

{ #category : 'accessing' }
DateAndTime >> dayOfWeekName [

	^ Week nameOfDay: self dayOfWeek
]

{ #category : 'accessing' }
DateAndTime >> dayOfYear [
	"This code was contributed by Dan Ingalls. It is equivalent to the terser
		^ jdn - (Year year: self year) start julianDayNumber + 1 but much quicker."


	^ self dayMonthYearDo:
		[ :d :m :y | | monthStart |
			monthStart := #(1 32 60 91 121 152 182 213 244 274 305 335) at: m.
			(m > 2 and: [ Year isLeapYear: y ])
				ifTrue: [ monthStart + d ]
				ifFalse: [ monthStart + d - 1 ]]
]

{ #category : 'accessing' }
DateAndTime >> daysInMonth [
	"Answer the number of days in the month represented by the receiver."


	^ self asMonth daysInMonth
]

{ #category : 'accessing' }
DateAndTime >> daysInYear [

 	"Answer the number of days in the year represented by the receiver."

 	^ self asYear daysInYear
]

{ #category : 'accessing' }
DateAndTime >> daysLeftInYear [
 	"Answer the number of days in the year after the date of the receiver."

 	^ self daysInYear - self dayOfYear
]

{ #category : 'accessing' }
DateAndTime >> duration [

	^ Duration zero
]

{ #category : 'accessing' }
DateAndTime >> firstDayOfMonth [

 	^ self asMonth start day
]

{ #category : 'private' }
DateAndTime >> hasEqualTicks: aDateAndTime [

	^ (self julianDayNumberUTC = aDateAndTime julianDayNumberUTC)
		and: [ (seconds = aDateAndTime secondsSinceMidnightUTC)
			and: [ nanos = aDateAndTime nanoSecond ] ]
]

{ #category : 'comparing' }
DateAndTime >> hash [
	^ (julianDayNumber hashMultiply bitXor: seconds) bitXor: nanos
]

{ #category : 'accessing' }
DateAndTime >> hour [

	^ self hour24
]

{ #category : 'accessing' }
DateAndTime >> hour12 [
	"Answer an <integer> between 1 and 12, inclusive, representing the hour
	of the day in the 12-hour clock of the local time of the receiver."

	^ self hour24 - 1 \\ 12 + 1
]

{ #category : 'accessing' }
DateAndTime >> hour24 [
	"Answer a number that represents the number of complete hours in the receiver's time part,
	 after the number of complete days has been removed."

 	^ self localSeconds // SecondsInHour \\ 24
]

{ #category : 'accessing' }
DateAndTime >> hours [

 	^ self hour
]

{ #category : 'testing' }
DateAndTime >> isLeapYear [

	^ Year isLeapYear: self year
]

{ #category : 'accessing' }
DateAndTime >> julianDayNumber [

	^ julianDayNumber + self julianDayOffset
]

{ #category : 'accessing' }
DateAndTime >> julianDayNumberUTC [

	^ julianDayNumber
]

{ #category : 'accessing' }
DateAndTime >> julianDayOffset [
	"Return the offset in julian days possibly introduced by the timezone offset"

	^ ((seconds + self offset asSeconds) / SecondsInDay) floor
]

{ #category : 'accessing' }
DateAndTime >> localSeconds [
	" Return the seconds since the epoch in local time."
	^ seconds + self offset asSeconds
]

{ #category : 'accessing' }
DateAndTime >> meridianAbbreviation [

	^ self asTime meridianAbbreviation
]

{ #category : 'accessing' }
DateAndTime >> middleOf: aDuration [
	"Return a Timespan where the receiver is the middle of the Duration"

	| duration |
	duration := aDuration asDuration.
	^ Timespan starting: (self - (duration / 2)) duration: duration
]

{ #category : 'accessing' }
DateAndTime >> midnight [
	"Answer a DateAndTime starting at midnight (towards the end of the day) local time"

	self dayMonthYearDo: [ :day :month :year |
			^ self class
				basicYear: year
				month: month
				day: day
				hour: 0
				minute: 0
				second: 0
				nanoSecond: 0
				offset: offset ]
]

{ #category : 'accessing' }
DateAndTime >> minute [
	"Answer a number that represents the number of complete minutes in the receiver' time part,
	after the number of complete hours has been removed."
	"(DateAndTime fromString: '2004-02-29T13:33:00+02:00') minute >>> 33"

 	^ self localSeconds // SecondsInMinute \\ 60
]

{ #category : 'accessing' }
DateAndTime >> minutes [

 	^ self minute
]

{ #category : 'accessing' }
DateAndTime >> month [

	^ self dayMonthYearDo: [ :d :m :y | m ]
]

{ #category : 'accessing' }
DateAndTime >> monthAbbreviation [

	^ self monthName copyFrom: 1 to: 3
]

{ #category : 'accessing' }
DateAndTime >> monthIndex [


 	^ self month
]

{ #category : 'accessing' }
DateAndTime >> monthName [

	^ Month nameOfMonth: self month
]

{ #category : 'accessing' }
DateAndTime >> nanoSecond [

	^ nanos
]

{ #category : 'accessing' }
DateAndTime >> noon [
	"Answer a DateAndTime starting at noon"

	^ self dayMonthYearDo:
		[ :d :m :y | self class year: y month: m day: d hour: 12 minute: 0 second: 0 offset: offset]
]

{ #category : 'initialization' }
DateAndTime >> normalizeSecondsAndNanos [
	(NanosInSecond <= nanos or: [ nanos < 0 ])
		ifTrue: [
			seconds := seconds + (nanos // NanosInSecond).
			nanos := nanos \\ NanosInSecond].
	(SecondsInDay <= seconds or: [ seconds < 0 ])
		ifTrue: [
			julianDayNumber := julianDayNumber + (seconds // SecondsInDay).
			seconds := seconds \\ SecondsInDay]
]

{ #category : 'accessing' }
DateAndTime >> offset [

	^ offset
]

{ #category : 'accessing' }
DateAndTime >> offset: aDuration [
	"Answer a <DateAndTime> equivalent to the receiver but with its local time
	being offset from UTC by offset, a Duration.
	Unlike #translateTo: this will NOT change the absolute in UTC "

	"We want to remove asDuration from SmallInteger and friends.
	so for now we explicit check."
	
	aDuration class = Duration 
		ifTrue: [  
		^ self class basicNew
		 	 ticks: self ticks offset: aDuration;
			  yourself ]
		ifFalse: [  
		^ self class basicNew
		 	 ticks: self ticks offset: (Duration seconds: aDuration);
			  yourself ]
		"since asDuration was defined as
			SmallInteger>>asDuration 
				^ Duration seconds: self
		
		It feels to me that there is a bug the duration should not be in seconds but in hours.		
				"
]

{ #category : 'accessing' }
DateAndTime >> printHMSOn: aStream [
	"Print just hh:mm:ss"

	self printHMSOn: aStream separatedBy: $:
]

{ #category : 'accessing' }
DateAndTime >> printHMSOn: aStream separatedBy: aSeparator [

	BasicDatePrinter default printHMS: self separatedBy: aSeparator on: aStream
]

{ #category : 'accessing' }
DateAndTime >> printHMSWithDashesOn: aStream [
	"Print just hh-mm-ss"

	self printHMSOn: aStream separatedBy: $-
]

{ #category : 'accessing' }
DateAndTime >> printMSOn: aStream [
	"Print just mm:ss"

	self minute printOn: aStream base: 10 length: 2 padded: true.
	aStream nextPut: $:.
	self second printOn: aStream base: 10 length: 2 padded: true
]

{ #category : 'printing' }
DateAndTime >> printOn: aStream [
	"Print as per ISO 8601 sections 5.3.3 and 5.4.1.
	Prints either:
		'YYYY-MM-DDThh:mm:ss.s+ZZ:zz:z' (for positive years) or '-YYYY-MM-DDThh:mm:ss.s+ZZ:zz:z' (for negative years)"

	^self printOn: aStream withLeadingSpace: false
]

{ #category : 'printing' }
DateAndTime >> printOn: aStream withLeadingSpace: printLeadingSpaceToo [

	BasicDatePrinter default printDateAndTime: self withLeadingSpace: printLeadingSpaceToo on: aStream
]

{ #category : 'accessing' }
DateAndTime >> printSeparateDateAndTimeOn: stream [
	"Print the receiver as separate Date and Time to stream.
	See also #readSeparateDateAndTimeFrom:"

	stream
		print: self asDate;
		space;
		print: self asTime
]

{ #category : 'accessing' }
DateAndTime >> printYMDOn: aStream [
	"Print just YYYY-MM-DD part.
	If the year is negative, prints out '-YYYY-MM-DD'."

	^ self printYMDOn: aStream withLeadingSpace: false
]

{ #category : 'accessing' }
DateAndTime >> printYMDOn: aStream withLeadingSpace: printLeadingSpaceToo [
	"Print just the year, month, and day on aStream.

	If printLeadingSpaceToo is true, then print as:
		' YYYY-MM-DD' (if the year is positive) or '-YYYY-MM-DD' (if the year is negative)
	otherwise print as:
		'YYYY-MM-DD' or '-YYYY-MM-DD' "

	| year month day |
	self dayMonthYearDo: [ :d :m :y | year := y. month := m. day := d ].
	year negative
		ifTrue: [ aStream nextPut: $- ]
		ifFalse: [ printLeadingSpaceToo ifTrue: [ aStream space ] ].
	year abs printOn: aStream base: 10 length: 4 padded: true.
	aStream nextPut: $-.
	month printOn: aStream base: 10 length: 2 padded: true.
	aStream nextPut: $-.
	day printOn: aStream base: 10 length: 2 padded: true
]

{ #category : 'accessing' }
DateAndTime >> rounded [
	"Answer a date and time to the nearest whole second"

	^ self species basicNew
		ticks:
			{ julianDayNumber.
			nanos *2 >= NanosInSecond
				ifTrue: [seconds + 1]
				ifFalse: [seconds].
			0 }
		offset: offset
]

{ #category : 'accessing' }
DateAndTime >> second [
	"Answer a number that represents the number of complete seconds in the receiver's time part,
	after the number of complete minutes has been removed."
   "(DateAndTime fromString: '2004-02-29T13:33:12+02:00') second >>> 12"

 	^ self localSeconds \\ 60
]

{ #category : 'accessing' }
DateAndTime >> seconds [

 	^ self second
]

{ #category : 'accessing' }
DateAndTime >> secondsSinceMidnightLocalTime [
	^ self localSeconds \\ SecondsInDay
]

{ #category : 'accessing' }
DateAndTime >> secondsSinceMidnightUTC [

	^ seconds
]

{ #category : 'private' }
DateAndTime >> setJdn: julDays seconds: secs nano: nanoSecs offset: anOffset [
	julianDayNumber := julDays.
	seconds := secs.
	nanos := nanoSecs.
	offset := anOffset.
	self normalizeSecondsAndNanos
]

{ #category : 'arithmetic' }
DateAndTime >> subtractReceiverToDateAndTime: aDateAndTime [
	"Subtract the receiver to the argument."
	
	^ Duration
		  seconds: SecondsInDay * (aDateAndTime julianDayNumberUTC - julianDayNumber) + (aDateAndTime secondsSinceMidnightUTC - seconds)
		  nanoSeconds: aDateAndTime nanoSecond - nanos
]

{ #category : 'private' }
DateAndTime >> ticks [
	"Private - answer an array with our instance variables. Assumed to be UTC "

	^ Array with: julianDayNumber with: seconds with: nanos
]

{ #category : 'private' }
DateAndTime >> ticks: ticks offset: utcOffset [
	"ticks is {julianDayNumber. secondCount. nanoSeconds}"

	self setJdn: (ticks at: 1) seconds: (ticks at: 2) nano: (ticks at: 3) offset: utcOffset
]

{ #category : 'accessing' }
DateAndTime >> timeZone [
	^ TimeZone offset: self offset
]

{ #category : 'accessing' }
DateAndTime >> timeZoneAbbreviation [

	^ self timeZone abbreviation
]

{ #category : 'accessing' }
DateAndTime >> timeZoneName [

	^ self timeZone name
]

{ #category : 'accessing' }
DateAndTime >> to: anEnd [
	"Answer a Timespan. anEnd conforms to protocol DateAndTime or protocol Timespan"

	^ Timespan starting: self ending: anEnd asDateAndTime
]

{ #category : 'accessing' }
DateAndTime >> to: anEnd by: aDuration [
	"Answer a Timespan. anEnd conforms to protocol DateAndTime or protocol Timespan"

	^ (Schedule starting: self ending: anEnd asDateAndTime)
		  schedule: (Array with: aDuration asDuration);
		  yourself
]

{ #category : 'accessing' }
DateAndTime >> to: anEnd by: aDuration do: aBlock [
	"Answer a Timespan. anEnd conforms to protocol DateAndTime or protocol Timespan"

	^ (self to: anEnd by: aDuration) scheduleDo: aBlock
]

{ #category : 'accessing' }
DateAndTime >> translateTo: anOffset [
	"Keep myself's representation and move it to another timezone offset.
	Note that unlike #offset: this WILL change the absolute time in UTC

	|t|
	t := DateAndTime now.
	t = (t offset: 2 hours).
	t = (t translateTo: 2 hours).
	"

	self dayMonthYearDo: [ :day :month :year |
			^ self class
				  year: year
				  month: month
				  day: day
				  hour: self hour
				  minute: self minute
				  second: self second
				  nanoSecond: self nanoSecond
				  offset: anOffset ]
]

{ #category : 'accessing' }
DateAndTime >> translateToUTC [
	" Move this represenation to UTC"
	
	^ self translateTo: Duration zero
]

{ #category : 'accessing' }
DateAndTime >> truncated [
	"Answer a date and time to the nearest preceding whole second"

	^ self species basicNew ticks: { julianDayNumber. seconds. 0 } offset: offset
]

{ #category : 'accessing' }
DateAndTime >> withoutOffset [

	^ self offset: Duration zero
]

{ #category : 'accessing' }
DateAndTime >> year [
	^ self dayMonthYearDo: [:d :m :y | y ]
]
