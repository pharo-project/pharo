"
I add arithmetic to the collections: operations between a collection and a number, or between two collections of the same size, element by element. I also add math functions and simple statistics, such as `average`, `max` and `stdev`.
I only hold extension methods.

```smalltalk
#(0 1 2) + #(10 20 30)
```

I am not part of the kernel that the bootstrap builds: `BaselineOfCompiler` loads me.
"
Class {
	#name : 'ManifestCollectionsArithmetic',
	#superclass : 'PackageManifest',
	#category : 'Collections-Arithmetic-Manifest',
	#package : 'Collections-Arithmetic',
	#tag : 'Manifest'
}

{ #category : 'meta data' }
ManifestCollectionsArithmetic class >> dependencies [
	^ #(#'Collections-Native' #'Collections-Unordered' #'Collections-Sequenceable' #Kernel #'Collections-Abstract')
]

{ #category : 'meta data' }
ManifestCollectionsArithmetic class >> packageName [
	^ #'Collections-Arithmetic'
]
