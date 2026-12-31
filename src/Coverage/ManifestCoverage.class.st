"
I measure which methods, and which sequences of statements in them, run during the execution of a block.

## Entry points

`CoverageCollector` takes the methods to watch and runs the block. It answers a `CoverageResult`, whose `methods` are the covered ones.

```smalltalk
CoverageCollector new
	methods: Point methods;
	runOn: [ (1@1) + (2@2) ]
```

## Interactions with other packages

*Depends on*: `Reflectivity`. I install a metalink on the watched methods, and remove it after the run.

*Used by*: `DrTests-TestCoverage`, to show the coverage of tests.
"
Class {
	#name : 'ManifestCoverage',
	#superclass : 'PackageManifest',
	#category : 'Coverage-Manifest',
	#package : 'Coverage',
	#tag : 'Manifest'
}
