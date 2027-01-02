"
I represent dates, times and durations, and I measure the time that code takes.

## Entry points

- `DateAndTime now`, `Date today` and `Time now`.
- `Duration`, which numbers create: `2 days`, `10 milliSeconds`.
- `Timespan` is a duration that starts at a given time. `Date`, `Week`, `Month` and `Year` are timespans.
- `DateParser` reads a date in a given format.
- `BlockClosure>>#timeToRun` measures a block, and `BlockClosure>>#valueWithin:onTimeout:` limits its time.

```smalltalk
DateAndTime now + 2 days
```

## Interactions with other packages

*Used by*: more than 100 packages.

## Extension points

Subclass `AbstractTimeZone` for another kind of time zone, such as `LocalTimeZone`, which follows the operating system.

## Platform and loading

I am loaded by the bootstrap.
"
Class {
	#name : 'ManifestSystemTime',
	#superclass : 'PackageManifest',
	#category : 'System-Time-Manifest',
	#package : 'System-Time',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestSystemTime class >> ruleClassNameInSelectorRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#'Time class' #dateAndTimeFromSeconds: #true)) #'2021-06-24T08:33:11.204551+02:00') )
]
