"
I hold what all the collections share: the class `Collection`, with the messages that only need `do:`, and the errors `CollectionIsEmpty`, `NotFound` and `SizeMismatch`.

## Interactions with other packages

*Depends on*: `Kernel` and `Collections-Strings`.

*Used by*:
- `Collections-Sequenceable`, `Collections-Unordered`, `Collections-Native` and the other `Collections-*` packages. Some of them extend `Collection` with the conversions to their classes, such as `asOrderedCollection` or `asSet`.
- The packages that define their own collections or signal my errors, such as `Traits`, `Clap-Core` and `Spec2-Core`.

*Must not depend on*: any package loaded after the kernel that the bootstrap builds, such as `Traits`. I am part of this kernel.
"
Class {
	#name : 'ManifestCollectionsAbstract',
	#superclass : 'PackageManifest',
	#category : 'Collections-Abstract-Manifest',
	#package : 'Collections-Abstract',
	#tag : 'Manifest'
}

{ #category : 'meta data' }
ManifestCollectionsAbstract class >> dependencies [
	^ #(#'Regex-Core' #'Collections-Strings' #'Collections-Streams' #'Collections-Support' #'Collections-Unordered' #Kernel #'Collections-Sequenceable' #'Collections-Native')
]

{ #category : 'meta-data - dependency analyser' }
ManifestCollectionsAbstract class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Collections-Streams' #'Collections-Sequenceable')
]

{ #category : 'meta data' }
ManifestCollectionsAbstract class >> packageName [
	^ #'Collections-Abstract'
]
