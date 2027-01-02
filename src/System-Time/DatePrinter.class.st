"
I print dates, times and date/times using a user supplied template.

A template is a String containing pattern letters and literal characters. Pattern letters are reserved, so wrap literal text in single quotes. Inside a quoted literal, two single quotes produce one single quote.

Supported patterns:
y	year: yy, yyyy
M	month: M, MM, MMM, MMMM
d	day of month: d, dd
E	day of week: EEE (abbreviated), EEEE (full)
H	hour 0-23: H, HH
h	hour 1-12: h, hh
m	minute: m, mm
s	second: s, ss
S	fraction of second: S through SSSSSSSSS
a	AM or PM

Examples:
(DatePrinter template: 'yyyy-MM-dd') format: Date today.
(DatePrinter template: 'EEEE, MMMM d, yyyy ''at'' HH:mm') format: DateAndTime now.
(DatePrinter template: 'hh:mm a') format: Time now.
"
Class {
	#name : 'DatePrinter',
	#superclass : 'Object',
	#instVars : [
		'template'
	],
	#category : 'System-Time',
	#package : 'System-Time'
}

{ #category : 'instance creation' }
DatePrinter class >> template: aString [

	^ self new
		template: aString;
		yourself
]

{ #category : 'accessing' }
DatePrinter >> template [

	^ template
]

{ #category : 'accessing' }
DatePrinter >> template: aString [

	template := aString
]

{ #category : 'formatting' }
DatePrinter >> format: aDateOrTime [

	^ String streamContents: [ :aStream |
		self print: aDateOrTime on: aStream ]
]

{ #category : 'formatting' }
DatePrinter >> print: aDateOrTime on: aStream [

	| characters index size character |
	template ifNil: [ Error signal: 'No date format template has been set.' ].
	characters := template asString.
	index := 1.
	size := characters size.
	[ index <= size ] whileTrue: [
		character := characters at: index.
		character = $'
			ifTrue: [ index := self printQuotedLiteralFrom: characters at: index on: aStream ]
			ifFalse: [
				character isLetter
					ifTrue: [
						| end pattern |
						end := index.
						[ end < size and: [ (characters at: end + 1) = character ] ] whileTrue: [ end := end + 1 ].
						pattern := characters copyFrom: index to: end.
						self printPattern: pattern for: aDateOrTime on: aStream.
						index := end + 1 ]
					ifFalse: [
						aStream nextPut: character.
						index := index + 1 ] ] ]
]

{ #category : 'private' }
DatePrinter >> printAmPm: count for: aDateOrTime on: aStream [

	count = 1
		ifFalse: [ ^ Error signal: 'AM/PM pattern must be a single a: ' , count printString ].
	(self valueFor: aDateOrTime field: #hour) < 12
		ifTrue: [ aStream nextPutAll: 'AM' ]
		ifFalse: [ aStream nextPutAll: 'PM' ]
]

{ #category : 'private' }
DatePrinter >> printDay: count for: aDateOrTime on: aStream [

	(count between: 1 and: 2)
		ifFalse: [ ^ Error signal: 'Day pattern must be d or dd: ' , count printString ].
	self printNumber: (self valueFor: aDateOrTime field: #dayOfMonth) digits: count on: aStream
]

{ #category : 'private' }
DatePrinter >> printFraction: count for: aDateOrTime on: aStream [

	| nanoSeconds |
	(count between: 1 and: 9)
		ifFalse: [ ^ Error signal: 'Fraction pattern must be S through SSSSSSSSS: ' , count printString ].
	nanoSeconds := self valueFor: aDateOrTime field: #nanoSecond.
	self
		printNumber: nanoSeconds // (10 raisedTo: 9 - count)
		digits: count
		on: aStream
]

{ #category : 'private' }
DatePrinter >> printHour12: count for: aDateOrTime on: aStream [

	| hour |
	(count between: 1 and: 2)
		ifFalse: [ ^ Error signal: '12-hour pattern must be h or hh: ' , count printString ].
	hour := (self valueFor: aDateOrTime field: #hour) \\ 12.
	hour = 0 ifTrue: [ hour := 12 ].
	self printNumber: hour digits: count on: aStream
]

{ #category : 'private' }
DatePrinter >> printHour24: count for: aDateOrTime on: aStream [

	(count between: 1 and: 2)
		ifFalse: [ ^ Error signal: '24-hour pattern must be H or HH: ' , count printString ].
	self printNumber: (self valueFor: aDateOrTime field: #hour) digits: count on: aStream
]

{ #category : 'private' }
DatePrinter >> printMinute: count for: aDateOrTime on: aStream [

	(count between: 1 and: 2)
		ifFalse: [ ^ Error signal: 'Minute pattern must be m or mm: ' , count printString ].
	self printNumber: (self valueFor: aDateOrTime field: #minute) digits: count on: aStream
]

{ #category : 'private' }
DatePrinter >> printMonth: count for: aDateOrTime on: aStream [

	| month name |
	(count between: 1 and: 4)
		ifFalse: [ ^ Error signal: 'Month pattern must be M through MMMM: ' , count printString ].
	month := self valueFor: aDateOrTime field: #monthIndex.
	count <= 2
		ifTrue: [ ^ self printNumber: month digits: count on: aStream ].
	name := Month nameOfMonth: month.
	count = 3 ifTrue: [ name := name copyFrom: 1 to: 3 ].
	aStream nextPutAll: name
]

{ #category : 'private' }
DatePrinter >> printNumber: anInteger digits: digitCount on: aStream [

	anInteger printOn: aStream base: 10 length: digitCount padded: true
]

{ #category : 'private' }
DatePrinter >> printPattern: aPattern for: aDateOrTime on: aStream [

	| letter count |
	letter := aPattern first.
	count := aPattern size.
	letter = $y ifTrue: [ ^ self printYear: count for: aDateOrTime on: aStream ].
	letter = $M ifTrue: [ ^ self printMonth: count for: aDateOrTime on: aStream ].
	letter = $d ifTrue: [ ^ self printDay: count for: aDateOrTime on: aStream ].
	letter = $E ifTrue: [ ^ self printWeekday: count for: aDateOrTime on: aStream ].
	letter = $H ifTrue: [ ^ self printHour24: count for: aDateOrTime on: aStream ].
	letter = $h ifTrue: [ ^ self printHour12: count for: aDateOrTime on: aStream ].
	letter = $m ifTrue: [ ^ self printMinute: count for: aDateOrTime on: aStream ].
	letter = $s ifTrue: [ ^ self printSecond: count for: aDateOrTime on: aStream ].
	letter = $S ifTrue: [ ^ self printFraction: count for: aDateOrTime on: aStream ].
	letter = $a ifTrue: [ ^ self printAmPm: count for: aDateOrTime on: aStream ].
	^ Error signal: 'Unsupported date format pattern: ' , aPattern
]

{ #category : 'private' }
DatePrinter >> printQuotedLiteralFrom: aString at: anIndex on: aStream [

	| index size character |
	index := anIndex + 1.
	size := aString size.
	(index <= size and: [ (aString at: index) = $' ])
		ifTrue: [
			aStream nextPut: $'.
			^ anIndex + 2 ].
	[ index <= size ] whileTrue: [
		character := aString at: index.
		character = $'
			ifTrue: [
				(index < size and: [ (aString at: index + 1) = $' ])
					ifTrue: [
						aStream nextPut: $'.
						index := index + 2 ]
					ifFalse: [ ^ index + 1 ] ]
			ifFalse: [
				aStream nextPut: character.
				index := index + 1 ] ].
	^ Error signal: 'Unterminated quote in date format template.'
]

{ #category : 'private' }
DatePrinter >> printSecond: count for: aDateOrTime on: aStream [

	(count between: 1 and: 2)
		ifFalse: [ ^ Error signal: 'Second pattern must be s or ss: ' , count printString ].
	self printNumber: (self valueFor: aDateOrTime field: #second) digits: count on: aStream
]

{ #category : 'private' }
DatePrinter >> printWeekday: count for: aDateOrTime on: aStream [

	| name |
	(count between: 1 and: 4)
		ifFalse: [ ^ Error signal: 'Weekday pattern must be E through EEEE: ' , count printString ].
	name := self weekdayNameFor: aDateOrTime.
	count < 4 ifTrue: [ name := name copyFrom: 1 to: 3 ].
	aStream nextPutAll: name
]

{ #category : 'private' }
DatePrinter >> printYear: count for: aDateOrTime on: aStream [

	| year |
	(count = 2 or: [ count = 4 ])
		ifFalse: [ ^ Error signal: 'Year pattern must be yy or yyyy: ' , count printString ].
	year := self valueFor: aDateOrTime field: #year.
	count = 2
		ifTrue: [ ^ self printNumber: year abs \\ 100 digits: 2 on: aStream ].
	year < 0 ifTrue: [ aStream nextPut: $- ].
	self printNumber: year abs digits: 4 on: aStream
]

{ #category : 'private' }
DatePrinter >> valueFor: aDateOrTime field: aSymbol [

	(aDateOrTime respondsTo: aSymbol)
		ifFalse: [ Error signal: 'DatePrinter cannot format ' , aSymbol asString , ' for ' , aDateOrTime class name asString ].
	^ aDateOrTime perform: aSymbol
]

{ #category : 'private' }
DatePrinter >> weekdayNameFor: aDateOrTime [

	(aDateOrTime respondsTo: #dayOfWeekName)
		ifTrue: [ ^ aDateOrTime dayOfWeekName asString ].
	(aDateOrTime respondsTo: #weekday)
		ifTrue: [ ^ aDateOrTime weekday asString ].
	^ Error signal: 'DatePrinter cannot format weekday for ' , aDateOrTime class name asString
]
