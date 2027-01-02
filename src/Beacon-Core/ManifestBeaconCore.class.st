"
I hold Beacon, a logging library built on announcements: the code emits signals, which are objects, and the loggers that listen to them record or print them.

## Entry points

- `Beacon` is the single point where all signals pass.
- `BeaconSignal` is the root of the signals. `StringSignal` holds a message, `WrapperSignal` any object, and `StackSignal` the stack of execution.
- `MemoryLogger` keeps the signals it receives, `CircularMemoryLogger` only the last ones, and `TranscriptLogger` prints them.

```smalltalk
MemoryLogger new
	runDuring: [ StringSignal emit: 'This is a message' ];
	entries
```

## Interactions with other packages

*Depends on*: `Announcements-Core`, to deliver the signals to the loggers.

*Used by*: `NewTools-Transcript`.

## Extension points

- `BeaconSignal` is subclassed to log domain events as objects instead of text.
- `SignalLogger` is subclassed to send the signals elsewhere.
"
Class {
	#name : 'ManifestBeaconCore',
	#superclass : 'PackageManifest',
	#category : 'Beacon-Core-Manifest',
	#package : 'Beacon-Core',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestBeaconCore class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Transcript-NonInteractive')
]

{ #category : 'code-critics' }
ManifestBeaconCore class >> ruleBadMessageRule2V1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#Beacon #loggersOf: #false)) #'2021-10-27T17:36:35.297975+00:00') )
]

{ #category : 'code-critics' }
ManifestBeaconCore class >> ruleClassNotReferencedRuleV1FalsePositive [
	^ #(#(#(#RGClassDefinition #(#TranscriptLogger)) #'2021-10-27T17:54:25.753664+00:00') #(#(#RGClassDefinition #(#CircularMemoryLogger)) #'2021-10-27T17:54:55.481727+00:00') )
]

{ #category : 'code-critics' }
ManifestBeaconCore class >> ruleCodeCruftLeftInMethodsRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#TranscriptLogger #nextPut: #false)) #'2021-10-27T17:50:25.160819+00:00') )
]

{ #category : 'code-critics' }
ManifestBeaconCore class >> ruleRefersToClassRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#'SignalLogger class' #startSingleGlobalLogger #true)) #'2021-10-27T17:42:20.023221+00:00') )
]
