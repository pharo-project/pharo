"
I measure where the time and the memory of a program go.

## Entry points

- `TimeProfiler` runs a block and shows where its time goes, in a window.
- `MessageTally` does the measure. It can also count the exact number of calls, with `tallySends:`.
- `AndreasSystemProfiler` is more precise: the virtual machine takes the samples.
- `SpaceTally` gives the memory used by the instances of each class.

```smalltalk
TimeProfiler spyOn: [ 1000 factorial printString ]
```

## Interactions with other packages

*Used by*: `NewTools-ProfilerUI`, which has another window for the results, and `Tool-MorphicProfiler`, which profiles the user interface.
"
Class {
	#name : 'ManifestToolProfilers',
	#superclass : 'PackageManifest',
	#category : 'Tool-Profilers-Manifest',
	#package : 'Tool-Profilers',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestToolProfilers class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'System-Localization' #'Transcript-NonInteractive')
]
