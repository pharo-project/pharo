"
This is the unit test for the class Time.


"
Class {
	#name : 'TimeTest',
	#superclass : 'ClassTestCase',
	#instVars : [
		'time',
		'aTime',
		'localTimeZoneToRestore',
		'clockToRestore'
	],
	#category : 'System-Time-Tests',
	#package : 'System-Time-Tests'
}

{ #category : 'coverage' }
TimeTest >> classToBeTested [

	^ self timeClass
]

{ #category : 'coverage' }
TimeTest >> selectorsToBeIgnored [

	 | deprecated private special primitives timing benchmarks |

	deprecated := #().
	private := #( #print24:on: #print24:showSeconds:on: ).
	special := #( #< #= #new #printOn: #storeOn: ).
	primitives := #( #primMillisecondClock #primSecondsClock #primUTCSecondsClock #primUTCMicrosecondsClock #primUTCMillisecondsClock #primMillisecondClockValue ).
	timing := #( #millisecondClockValue #milliseconds:since: #millisecondsSince: ).
	benchmarks := #( #benchmarkMillisecondClock #benchmarkPrimitiveResponseDelay ).

	^ super selectorsToBeIgnored, deprecated, private, special, primitives, timing, benchmarks
]

{ #category : 'running' }
TimeTest >> setUp [
	super setUp.
	clockToRestore := Time clock.
	localTimeZoneToRestore := DateAndTime localTimeZone.
	DateAndTime localTimeZone: TimeZone default.
	time := self timeClass fromSeconds: 14567.		"4:02:47 am"
	aTime := Time readFrom: '12:34:56 pm' readStream
]

{ #category : 'running' }
TimeTest >> tearDown [
	Time clock: clockToRestore.
	DateAndTime localTimeZone: localTimeZoneToRestore.
	super tearDown
]

{ #category : 'tests' }
TimeTest >> testAccessing [
	self
		assert: time hours equals: 4;
		assert: time minutes equals: 2;
		assert: time seconds equals: 47;
		assert: time asSeconds equals: 14567
]

{ #category : 'tests' }
TimeTest >> testAddSeconds [
	self assert: (aTime addSeconds: 1) equals: (Time readFrom: '12:34:57' readStream).
	self assert: (aTime addSeconds: 60) equals: (Time readFrom: '12:35:56' readStream).
	self assert: (aTime addSeconds: 3600) equals: (Time readFrom: '13:34:56' readStream).
	self should: [aTime addSeconds: 24 * 60 * 60]  raise:  TimeError
]

{ #category : 'tests' }
TimeTest >> testAddTime [
	self assert: (aTime addTime: '2:30:17' asTime) equals: ('15:05:13' asTime)
]

{ #category : 'tests' }
TimeTest >> testArithmetic [
	| t1 t2 t3 |
	t1 := time addSeconds: 70.	"4:03:57 am"
	self
		assert: t1 hours equals: 4;
		assert: t1 minutes equals: 3;
		assert: t1 seconds equals: 57.

	t2 := t1 addTime: (self timeClass fromSeconds: 60 * 60 * 5).
	self
		assert: t2 hours equals: 9;
		assert: t2 minutes equals: 3;
		assert: t2 seconds equals: 57.

	t3 := t2 subtractTime: (self timeClass fromSeconds: 60 * 60 * 5 + 70).
	self assert: t3 equals: time
]

{ #category : 'tests' }
TimeTest >> testAsDate [
	self assert: aTime asDate equals: Date current
]

{ #category : 'tests' }
TimeTest >> testAsDateAndTime [
	
	self 
		assert: aTime asDateAndTime 
		equals: DateAndTime current midnight + aTime
]

{ #category : 'tests' }
TimeTest >> testAsDuration [
	self
		assert: aTime asDuration
		equals:
			(Duration
				days: 0
				hours: 12
				minutes: 34
				seconds: 56)
]

{ #category : 'tests' }
TimeTest >> testAsMilliSeconds [

	self 
		assert: aTime asMilliSeconds
	 	equals: 45296000
]

{ #category : 'tests' }
TimeTest >> testAsNanoSeconds [
	self assert: aTime asNanoSeconds equals: 45296000000000
]

{ #category : 'tests' }
TimeTest >> testAsSeconds [
	self assert: aTime asSeconds equals: 45296
]

{ #category : 'tests' }
TimeTest >> testAsTime [
	self assert: aTime asTime equals: aTime
]

{ #category : 'tests' }
TimeTest >> testAsWeek [
	self assert: aTime asWeek equals: (DateAndTime current midnight + aTime) asWeek
]

{ #category : 'tests' }
TimeTest >> testAsYear [
	self assert: aTime asYear equals: (DateAndTime current midnight + aTime) asYear
]

{ #category : 'tests' }
TimeTest >> testClockMicrosecondsToRun [
	"A clock that advances by 250 microseconds per read: the block is timed with two reads."

	Time clock: (TimeTestClock microseconds: 1000000 step: 250).
	self assert: [  ] microsecondsToRun equals: 250
]

{ #category : 'tests' }
TimeTest >> testClockMillisecondClock [
	"The milliseconds of the clock stay near the real ones: other processes read them while the clock is set."

	| base |
	base := Time millisecondClockValue.
	Time clock: (TimeTestClock microseconds: 5000000 step: 0 milliseconds: base + 1000).
	self assert: Time millisecondClockValue equals: base + 1000.
	self assert: (Time millisecondsSince: base) equals: 1000
]

{ #category : 'tests' }
TimeTest >> testClockNilBringsSystemClockBack [
	"3755387045123456 is 2020-01-02 03:04:05.123456 UTC, in microseconds since 1901."

	Time clock: (TimeTestClock microseconds: 3755387045123456 step: 0).
	self assert: Time microsecondClockValue equals: 3755387045123456.
	Time clock: nil.
	self assert: Time clock isNil.
	self assert: Time microsecondClockValue > 3755387045123456
]

{ #category : 'tests' }
TimeTest >> testClockSetAnswersTime [
	"3755387045123456 is 2020-01-02 03:04:05.123456 UTC, in microseconds since 1901."

	| clock |
	clock := TimeTestClock microseconds: 3755387045123456 step: 0.
	Time clock: clock.
	self assert: Time clock identicalTo: clock.
	self assert: Time microsecondClockValue equals: 3755387045123456.
	self assert: Time totalSeconds equals: 3755387045.
	self assert: Time nowUTC equals: (Time seconds: 11045 nanoSeconds: 123456000).
	"The local time zone of the test is UTC (see #setUp)"
	self assert: Time now equals: (Time seconds: 11045 nanoSeconds: 123456000).
	self
		assert: DateAndTime now asUTC
		equals: (DateAndTime year: 2020 month: 1 day: 2 hour: 3 minute: 4 second: 5 nanoSecond: 123456000 offset: Duration zero).
	"Two hours east of UTC"
	DateAndTime localTimeZone: (TimeZone offset: 2 hours name: 'Test Time' abbreviation: 'TT').
	self assert: Time now equals: (Time seconds: 11045 + 7200 nanoSeconds: 123456000).
	self
		assert: DateAndTime now asUTC
		equals: (DateAndTime year: 2020 month: 1 day: 2 hour: 3 minute: 4 second: 5 nanoSecond: 123456000 offset: Duration zero)
]

{ #category : 'tests' }
TimeTest >> testClockStartUpFalseKeepsTheClock [
	"A save in the running image starts the session again without resuming: the clock stays."

	| clock |
	clock := TimeTestClock microseconds: 3755387045123456 step: 0.
	Time clock: clock.
	Time startUp: false.
	self assert: Time clock identicalTo: clock.
	self assert: Time microsecondClockValue equals: 3755387045123456
]

{ #category : 'tests' }
TimeTest >> testClockStartUpKeepsTheStartUpOfASubclass [
	"Time class >> #startUp: goes on with the inherited behavior, which sends #startUp."

	| subclass |
	subclass := Time newAnonymousSubclass.
	subclass class compile: 'startUp ^ #subclassStartUp'.
	Time clock: (TimeTestClock microseconds: 3755387045123456 step: 0).
	self assert: (subclass startUp: true) equals: #subclassStartUp.
	self assert: Time clock isNil
]

{ #category : 'tests' }
TimeTest >> testClockStartUpTrueDropsTheClock [
	"The image really starts: the clock does not survive it."

	Time clock: (TimeTestClock microseconds: 3755387045123456 step: 0).
	Time startUp: true.
	self assert: Time clock isNil.
	self assert: Time microsecondClockValue > 3755387045123456
]

{ #category : 'tests' }
TimeTest >> testClockSystemByDefault [
	| first second |
	self assert: Time clock isNil.
	first := Time microsecondClockValue.
	second := Time microsecondClockValue.
	self assert: second >= first
]

{ #category : 'tests' }
TimeTest >> testComparing [
	| t1 t2 t3 |
	t1 := self timeClass fromSeconds: 14567.	"4:02:47 am"
	t2 := self timeClass fromSeconds: 5000.	"1:23:20 am"
	t3 := self timeClass fromSeconds: 80000.	"10:13:20 pm"

	self
		assert: time equals: t1;
		assert: time hash equals: t1 hash;
		assert: time equals: time copy.
	self
		deny: t1 < t2;
		assert: t1 < t3
]

{ #category : 'tests' }
TimeTest >> testConverting [
	self assert: time asSeconds equals: 14567
]

{ #category : 'tests' }
TimeTest >> testDuration [
	self assert: aTime duration equals: 0 seconds
]

{ #category : 'tests' }
TimeTest >> testEqual [
	self assert: aTime equals: (Time readFrom: '12:34:56' readStream).
	self assert: aTime equals: (Time readFrom: '12:34:56.00' readStream).
	self assert: aTime equals: (Time readFrom: '12:34:56.0000' readStream)
]

{ #category : 'tests' }
TimeTest >> testFromSeconds [
	| t |
	t := self timeClass fromSeconds: 14567.
	self assert: t equals: time
]

{ #category : 'tests' }
TimeTest >> testGeneralInquiries [
	| date aDateAndTime |

	date := Date readFrom: '2-6-1973' pattern: 'd-m-y'.
	time := '4:02:47 am' asTime.
	aDateAndTime := self timeClass dateAndTimeFromSeconds: (2285280000 + 14567).
	self
		assert: aDateAndTime equals: {date. time}
]

{ #category : 'tests' }
TimeTest >> testHhmm24 [
	self assert: aTime hhmm24 equals: '1234'
]

{ #category : 'tests' }
TimeTest >> testHour [
	self assert: aTime hour equals: 12.
	self assert: aTime hour12 equals: 12.
	self assert: aTime hour24 equals: 12.
	self assert: aTime hours equals: 12
]

{ #category : 'tests' }
TimeTest >> testLessThan [
	self assert: aTime < (Time fromString: '12:34:57')
]

{ #category : 'tests' }
TimeTest >> testMeridianAbbreviation [
	self assert: aTime meridianAbbreviation equals: 'PM'
]

{ #category : 'tests - deprecated' }
TimeTest >> testMinute [
	self assert: aTime minute equals: 34.
	self assert: aTime minutes equals: 34
]

{ #category : 'tests' }
TimeTest >> testMinutes [
	self assert: aTime minutes equals: 34.

]

{ #category : 'tests' }
TimeTest >> testNanoConstructor [
	| timeFromString timeFromNano timeFromNanoSecond |
	timeFromString := Time fromString: '01:23:45.67809'.
	timeFromNano := Time
		hour: 1
		minute: 23
		second: 45
		nano: 67809.
	timeFromNanoSecond := Time
		hour: 1
		minute: 23
		second: 45
		nanoSecond: 67809.

	self
		assert: timeFromString equals: timeFromNano;
		deny: timeFromNano equals: timeFromNanoSecond.

	timeFromString := Time fromString: '01:23:45.0'.
	timeFromNano := Time
		hour: 1
		minute: 23
		second: 45
		nano: 0.

	self assert: timeFromString equals: timeFromNano.

	timeFromString := Time fromString: '01:23:45.1234567890'.
	timeFromNano := Time
		hour: 1
		minute: 23
		second: 45
		nano: 1234567890.

	self assert: timeFromString equals: timeFromNano
]

{ #category : 'tests - deprecated' }
TimeTest >> testNanoSecond [
	self assert: aTime nanoSecond equals: 0
	"Right now all times all seconds"
]

{ #category : 'tests' }
TimeTest >> testNanoSeconds [
	self assert: aTime nanoSeconds equals: 0
	"Right now all times all seconds"
]

{ #category : 'tests' }
TimeTest >> testNewSeconds [
	self assert: self timeClass new seconds equals: 0
]

{ #category : 'tests - printing' }
TimeTest >> testPrint24 [
	self assert: aTime print24 equals: '12:34:56'
]

{ #category : 'tests - printing' }
TimeTest >> testPrint24On [
	self assert: (String streamContents: [ :str | aTime print24: true on: str ]) equals: '12:34:56'
]

{ #category : 'tests - printing' }
TimeTest >> testPrint24OnWithPM [
	self assert: (String streamContents: [ :str | aTime print24: false on: str ]) equals: '12:34:56 pm'
]

{ #category : 'tests - printing' }
TimeTest >> testPrint24OnWithoutSeconds [
	self assert: (String streamContents: [ :str | aTime print24: true showSeconds: true on: str ]) equals: '12:34:56'
]

{ #category : 'tests - printing' }
TimeTest >> testPrint24withNanos [
	self assert: '12:34:56.1' asTime print24 equals: '12:34:56'
]

{ #category : 'tests - printing' }
TimeTest >> testPrintMinutes [
	self assert: aTime printMinutes equals: '12:34 pm'
]

{ #category : 'tests - printing' }
TimeTest >> testPrintOn [
	self assert: (String streamContents: [ :str | aTime printOn: str ]) equals: '12:34:56 pm'
]

{ #category : 'tests' }
TimeTest >> testPrintStringNanos [
	self
		assert:
			(Time
				hour: 15
				minute: 15
				second: 15
				nanoSecond: 150 * 1000000) printString
		equals: '3:15:15.15 pm'
]

{ #category : 'tests - printing' }
TimeTest >> testPrinting [
	self
		assert: time printString equals: '4:02:47 am';
		assert: time intervalString equals: '4 hours 2 minutes 47 seconds';
		assert: time print24 equals: '04:02:47';
		assert: time printMinutes equals: '4:02 am';
		assert: time hhmm24 equals: '0402'
]

{ #category : 'tests - input' }
TimeTest >> testReadFrom [
	| string t |
	string := '4:02:47 am'.
	t := self timeClass readFrom: string readStream.
	self assert: time printString equals: t printString
]

{ #category : 'tests - input' }
TimeTest >> testReadFromWithError [

	#('invalid' '0:invalid' '1 invalid' '1 pm is the afternoon' '1250 Fake St, New York, USA 12345' '13000 AM' '25:69:1239' '1,3,6') do: [ :each |
	self should: [self timeClass readFrom: each readStream] raise: Error.]
]

{ #category : 'tests - input' }
TimeTest >> testReadFromWithNanos [
	#('4:02:47.5 am' '4:02:55.521 pm')
		do: [ :each |
			| t |
			t := self timeClass readFrom: each readStream.
			self assert: t printString equals: each ]
	"there is a bug with 520 instead of 521"
]

{ #category : 'tests' }
TimeTest >> testSeconds [
	self assert: aTime second equals: 56.
	self assert: aTime seconds equals: 56
]

{ #category : 'tests' }
TimeTest >> testSecondsFromReadFrom [
	self assert: (Time readFrom: '20:33:14.321-05:00' readStream) seconds equals: 14
]

{ #category : 'tests' }
TimeTest >> testStartUpIsRegisteredBeforeTheDefaultPriority [
	"The clock is dropped before the handlers of the default priority, among them the one that handles the command line."

	| manager startUpList position |
	manager := SessionManager default.
	startUpList := manager startupList collect: [ :each | each handlerId ].
	self assert: (manager hasRegistered: #Time).
	position := startUpList indexOf: #Time.
	(manager systemCategory listAtPriority: manager defaultPriority) do: [ :each |
		self assert: position < (startUpList indexOf: each handlerId) ]
]

{ #category : 'tests' }
TimeTest >> testStoreOn [
	self assert: (String streamContents: [ :str | aTime storeOn: str ]) equals: '''12:34:56 pm'' asTime'
]

{ #category : 'tests' }
TimeTest >> testStoring [
	self
		assert: time storeString equals: '''4:02:47 am'' asTime';
		assert: time equals: '4:02:47 am' asTime
]

{ #category : 'tests' }
TimeTest >> testSubtractTime [
	self assert: (aTime subtractTime: aTime) equals: (Time readFrom: '00:00:00' readStream)
]

{ #category : 'tests' }
TimeTest >> testTicks [
	self assert: aTime ticks equals: #(0 45296 0).
	self assert: aTime equals: (Time new ticks: #(0 45296 0))
]

{ #category : 'tests' }
TimeTest >> testValidationSeconds [
	| day |
	day := 24 * 60 * 60.
	self should: [ Time seconds: day ] raise: TimeError.
	self shouldnt: [ Time seconds: day - 1 ] raise: TimeError.
	
	self should: [ Time seconds: day nanoSeconds: 0 ] raise: TimeError.
	self shouldnt: [ Time seconds: day - 1 nanoSeconds: 0 ] raise: TimeError.
	
	self should: [ Time new seconds: day nanoSeconds: 0 ] raise: TimeError.
	self shouldnt: [ Time seconds: day - 1 nanoSeconds: 0 ] raise: TimeError.
]

{ #category : 'tests' }
TimeTest >> testValidationSecondsNegativeTime [
	
	self should: [ Time seconds: -1 ] raise: TimeError.
	self should: [ Time seconds: -1 nanoSeconds: 0 ] raise: TimeError.
	self should: [ Time new seconds: -1 nanoSeconds: 0 ] raise: TimeError
]

{ #category : 'tests' }
TimeTest >> testValidationTicks [
	| day |
	day := 24*60*60.
	self should: [ Time new ticks: {0. day. 0}] raise: TimeError.
	self should: [ Time new ticks: {0. -1. 0}] raise: TimeError.
	self should: [ Time new ticks: {0. 0. 1000000000}] raise: TimeError.
	self should: [ Time new ticks: {0. 0. -1}] raise: TimeError
]

{ #category : 'tests' }
TimeTest >> testValidationWallClock [
	self should: [ Time hour: 24 minute: 0 second: 0] raise: TimeError.
	self should: [ Time hour: -1 minute: 0 second: 0] raise: TimeError.
	self should: [ Time hour: 0 minute: 60 second: 0] raise: TimeError.
	self should: [ Time hour: 0 minute: -1 second: 0] raise: TimeError.
	self should: [ Time hour: 0 minute: 0 second: 60] raise: TimeError.
	self should: [ Time hour: 0 minute: 0 second: -1] raise: TimeError
]

{ #category : 'setup' }
TimeTest >> timeClass [

	^ Time
]

{ #category : 'tests' }
TimeTest >> testFromStringRejectsTrailingCharacters [

	#( '23:01+' '23:01-' '23:01+bogus' '23:01-bogus' '23:01Zbogus' '21:01+02:00' )
		do: [ :each | self should: [ self timeClass fromString: each ] raise: Error ]
]
