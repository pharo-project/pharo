"
I hold the collections that find their elements by hash and not by position: `Set`, `Bag` and `Dictionary`.

Each has variants:
- The *identity* ones, such as `IdentitySet`, compare with `==` instead of `=`.
- The *pluggable* ones, such as `PluggableSet`, compare with blocks given by the user.
- `SmallDictionary` is faster for few elements.

The dictionaries that keep the order of insertion are in `Collections-Sequenceable`, and the collections that hold their elements weakly are in `Collections-Weak`.

## Interactions with other packages

*Depends on*: `Collections-Abstract`, `Collections-Sequenceable` and `Collections-Support`.

*Used by*: almost every package.

I am part of the kernel that the bootstrap builds.
"
Class {
	#name : 'ManifestCollectionsUnordered',
	#superclass : 'PackageManifest',
	#category : 'Collections-Unordered-Manifest',
	#package : 'Collections-Unordered',
	#tag : 'Manifest'
}

{ #category : 'meta data' }
ManifestCollectionsUnordered class >> dependencies [
	^ #(#'Collections-Strings' #'Collections-Support' #Kernel #'Collections-Sequenceable' #'Collections-Abstract')
]

{ #category : 'meta-data - dependency analyser' }
ManifestCollectionsUnordered class >> manuallyResolvedDependencies [
	^ #(#'Collections-Streams' #'Math-Operations-Extensions' #'System-Support')
]

{ #category : 'meta data' }
ManifestCollectionsUnordered class >> packageName [
	^ #'Collections-Unordered'
]

{ #category : 'code-critics' }
ManifestCollectionsUnordered class >> ruleDefinesEqualNotHashRuleV1FalsePositive [
	^ #(#(#(#RGClassDefinition #(#Set)) #'2023-01-04T10:19:27.364+01:00') )
]
