"
I hold the small objects that the collections are made of: `Association`, the pair of a key and a value stored in a dictionary, `Link`, the element of a `LinkedList`, and `CollectionElement`, which lets a set contain `nil`.

## Interactions with other packages

*Used by*:
- `Kernel`: a `Process` is a `Link`, so that the scheduler puts it in its lists.
- `Kernel-CodeModel`: the properties of a compiled method are associations.
- `Collections-Unordered` and `Collections-Weak`.

I am part of the kernel that the bootstrap builds.
"
Class {
	#name : 'ManifestCollectionsSupport',
	#superclass : 'PackageManifest',
	#category : 'Collections-Support-Manifest',
	#package : 'Collections-Support',
	#tag : 'Manifest'
}

{ #category : 'meta data' }
ManifestCollectionsSupport class >> dependencies [
	^ #(#'Collections-Strings' #'Collections-Native' #'Collections-Unordered' #Kernel #'Collections-Abstract')
]

{ #category : 'meta-data - dependency analyser' }
ManifestCollectionsSupport class >> manuallyResolvedDependencies [
	^ #(#'Collections-Streams')
]

{ #category : 'meta data' }
ManifestCollectionsSupport class >> packageName [
	^ #'Collections-Support'
]
