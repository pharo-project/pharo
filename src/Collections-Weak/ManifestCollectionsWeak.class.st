"
I hold the collections that do not keep their elements in memory: when nothing else references an element, the garbage collector can remove it. Use them for caches and registries.

The dictionaries are weak on their keys (`WeakKeyDictionary`, `WeakIdentityKeyDictionary`) or on their values (`WeakValueDictionary`). `WeakSet`, `WeakArray` and `WeakOrderedCollection` are weak on their elements.

## Interactions with other packages

*Depends on*: `Collections-Unordered` and `Collections-Sequenceable`, whose classes I subclass.

*Used by*: `Kernel-CodeModel`, `Collections-Strings` for the table of the symbols, `Reflectivity` and `Monticello`.

I am part of the kernel that the bootstrap builds.
"
Class {
	#name : 'ManifestCollectionsWeak',
	#superclass : 'PackageManifest',
	#category : 'Collections-Weak-Manifest',
	#package : 'Collections-Weak',
	#tag : 'Manifest'
}

{ #category : 'meta data' }
ManifestCollectionsWeak class >> dependencies [
	^ #(#'System-Finalization' #'Collections-Support' #'Collections-Sequenceable' #'Collections-Unordered' #'Collections-Abstract' #Kernel)
]

{ #category : 'meta-data - dependency analyser' }
ManifestCollectionsWeak class >> manuallyResolvedDependencies [
	^ #('Collections-Streams')
]

{ #category : 'meta data' }
ManifestCollectionsWeak class >> packageName [
	^ #'Collections-Weak'
]
