"
I measure how good the code completion is: I remove the end of the message or variable names written in a package, ask the completion to find them back, and record the rank of the right answer, the time and the memory.

`CoStaticBenchmarksMessage` measures the messages, and `CoStaticBenchmarksVariables` the names of variables. This example measures the messages of the package `NECompletion` and inspects the result:

```smalltalk
CoStaticBenchmarks messageBenchmarksOnNECompletion
```

*Depends on*: `HeuristicCompletion-Model`, which I measure, and `Spec2-Core`, for the tables of results in the inspector.
"
Class {
	#name : 'ManifestHeuristicCompletionBenchmarks',
	#superclass : 'PackageManifest',
	#category : 'HeuristicCompletion-Benchmarks-Manifest',
	#package : 'HeuristicCompletion-Benchmarks',
	#tag : 'Manifest'
}
