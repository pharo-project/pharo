"
SUnit tests for DatePrinter
"
Class {
	#name : 'DatePrinterTest',
	#superclass : 'TestCase',
	#instVars : [
		'date',
		'time',
		'dateAndTime'
	],
	#category : 'System-Time-Tests',
	#package : 'System-Time-Tests'
}

{ #category : 'running' }
DatePrinterTest >> setUp [

	super setUp.
	date := Date year: 2024 month: 3 day: 7.
	time := Time hour: 16 minute: 5 second: 6 nanoSecond: 123456789.
	dateAndTime := DateAndTime
		year: 2024
		month: 3
		day: 7
		hour: 16
		minute: 5
		second: 6
		nanoSecond: 123456789
		offset: Duration zero
]

{ #category : 'tests' }
DatePrinterTest >> testDateFormatting [

	self assert: ((DatePrinter template: 'yyyy-MM-dd') format: date) equals: '2024-03-07'.
	self assert: ((DatePrinter template: 'd/M/yy') format: date) equals: '7/3/24'.
	self assert: ((DatePrinter template: 'M/d/yy') format: (Date year: 2004 month: 1 day: 3)) equals: '1/3/04'.
	self assert: ((DatePrinter template: 'MM/dd/yy') format: (Date year: 2004 month: 1 day: 3)) equals: '01/03/04'.
	self assert: ((DatePrinter template: 'EEEE, MMMM d, yyyy') format: date) equals: 'Thursday, March 7, 2024'.
	self assert: ((DatePrinter template: 'EEE MMM dd yy') format: date) equals: 'Thu Mar 07 24'
]

{ #category : 'tests' }
DatePrinterTest >> testDateAndTimeFormatting [

	self assert: ((DatePrinter template: 'yyyy-MM-dd HH:mm:ss') format: dateAndTime) equals: '2024-03-07 16:05:06'.
	self assert: ((DatePrinter template: 'EEEE, MMMM d, yyyy ''at'' hh:mm:ss a') format: dateAndTime) equals: 'Thursday, March 7, 2024 at 04:05:06 PM'
]

{ #category : 'tests' }
DatePrinterTest >> testEmptyTemplate [

	self assert: ((DatePrinter template: '') format: date) equals: ''
]

{ #category : 'tests' }
DatePrinterTest >> testErrors [

	self should: [ (DatePrinter template: 'yyyy-MM-dd HH') format: date ] raise: Error.
	self should: [ (DatePrinter template: 'yyyy-MM-dd') format: time ] raise: Error.
	self should: [ (DatePrinter template: 'EEEE') format: time ] raise: Error.
	self should: [ (DatePrinter template: 'yyyyy') format: date ] raise: Error.
	self should: [ (DatePrinter template: 'HHH') format: time ] raise: Error.
	self should: [ (DatePrinter template: 'yyyy-MM-dd') format: nil ] raise: Error.
	self should: [ (DatePrinter template: 'yyyy-MM-dd q') format: date ] raise: Error.
	self should: [ (DatePrinter template: 'yyyy-MM-dd ''unterminated') format: date ] raise: Error.
	self should: [ DatePrinter new format: date ] raise: Error
]

{ #category : 'tests' }
DatePrinterTest >> testFractionalSeconds [

	self assert: ((DatePrinter template: 'ss.SSS') format: time) equals: '06.123'.
	self assert: ((DatePrinter template: 'SSSSSS') format: time) equals: '123456'.
	self assert: ((DatePrinter template: 'SSSSSSSSS') format: time) equals: '123456789'.
	self assert: ((DatePrinter template: 'SSS') format: (Time hour: 1 minute: 2 second: 3)) equals: '000'
]

{ #category : 'tests' }
DatePrinterTest >> testQuotedLiterals [

	self assert: ((DatePrinter template: 'HH''h''mm') format: time) equals: '16h05'.
	self assert: ((DatePrinter template: '''Date:'' yyyy-MM-dd') format: date) equals: 'Date: 2024-03-07'.
	self assert: ((DatePrinter template: 'yyyy''''MM') format: date) equals: '2024''03'
]

{ #category : 'tests' }
DatePrinterTest >> testTimeFormatting [

	self assert: ((DatePrinter template: 'HH:mm:ss') format: time) equals: '16:05:06'.
	self assert: ((DatePrinter template: 'H:m:s') format: time) equals: '16:5:6'.
	self assert: ((DatePrinter template: 'hh:mm a') format: time) equals: '04:05 PM'.
	self assert: ((DatePrinter template: 'h:mm a') format: (Time hour: 0 minute: 5 second: 0)) equals: '12:05 AM'.
	self assert: ((DatePrinter template: 'h:mm a') format: (Time hour: 12 minute: 5 second: 0)) equals: '12:05 PM'.
	self assert: ((DatePrinter template: 'h:mm a') format: (Time hour: 9 minute: 5 second: 0)) equals: '9:05 AM'
]
