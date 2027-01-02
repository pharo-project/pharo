"
I hold the collections whose elements have an order: `Array`, `OrderedCollection`, `SortedCollection`, `Interval`, `LinkedList`, `Heap`, and `OrderedDictionary`, which keeps the order of insertion of its keys.
I also hold `SharedQueue`, which several processes can use at the same time.

`SequenceableCollection` is the root of the collections accessed by index. The strings and the arrays of numbers inherit from it, in `Collections-Strings` and `Collections-Native`.

## Interactions with other packages

*Depends on*: `Kernel`, and the other `Collections-*` packages of the kernel. We need each other.

*Used by*: almost every package.

I am part of the kernel that the bootstrap builds.
"
Class {
	#name : 'ManifestCollectionsSequenceable',
	#superclass : 'PackageManifest',
	#category : 'Collections-Sequenceable-Manifest',
	#package : 'Collections-Sequenceable',
	#tag : 'Manifest'
}

{ #category : 'meta data' }
ManifestCollectionsSequenceable class >> dependencies [
	^ #(#'Collections-Strings' #'Collections-Streams' #'Collections-Unordered' #Kernel #'Collections-Abstract')
]

{ #category : 'meta-data - dependency analyser' }
ManifestCollectionsSequenceable class >> manuallyResolvedDependencies [
	^ #(#'Collections-Support' #'System-Support')
]

{ #category : 'meta data' }
ManifestCollectionsSequenceable class >> packageName [
	^ #'Collections-Sequenceable'
]
