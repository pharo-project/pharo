"
I measure how many times a block runs in a given time, and I compare two blocks.

```smalltalk
[ 100 factorial ] benchFor: 1 second.
[ 2 squared ] benchCompareTo: [ 2 * 2 ]
```

The result of a measure is a `BenchmarkResult`. The result of a comparison is a `BenchmarkComparison`, which is in `System-Time`.
To know where the time goes, use a profiler of `Tool-Profilers` instead.
"
Class {
	#name : 'ManifestSystemBenchmark',
	#superclass : 'PackageManifest',
	#category : 'System-Benchmark-Manifest',
	#package : 'System-Benchmark',
	#tag : 'Manifest'
}
