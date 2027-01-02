"
I produce random values: numbers, elements of a collection, shuffled collections and unique identifiers.

## Entry points

- `atRandom` and `shuffled`, sent to a collection, and `atRandom` sent to an integer.
- `Random` is a generator. Give it a seed to get the same values each time.
- `SharedRandom globalGenerator` is the generator that the whole image shares. It can be used by several processes.
- `UUID new` answers a unique identifier.

```smalltalk
(Random seed: 42) nextInteger: 10
```

## Interactions with other packages

*Used by*: `FileSystem-Disk`, for the names of the temporary files, `Monticello` and `Iceberg`, for the identifiers of versions, and `SUnit-Core`, to run the tests of a suite in a random order that a seed can reproduce.
"
Class {
	#name : 'ManifestRandomCore',
	#superclass : 'PackageManifest',
	#category : 'Random-Core-Manifest',
	#package : 'Random-Core',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestRandomCore class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'System-NumberPrinting' #NumberParser)
]

{ #category : 'accessing' }
ManifestRandomCore class >> packageName [
	^ 'Random-Core'
]
