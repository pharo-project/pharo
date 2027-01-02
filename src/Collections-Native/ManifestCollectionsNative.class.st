"
I hold the arrays whose elements are raw numbers and not objects: bytes, integers of 16, 32 and 64 bits, and floats of 32 and 64 bits. They take less memory than an `Array`, and primitives and external libraries can read them directly.
`ByteArray` is the most used. The comment of `WordArray` explains what they share.

## Interactions with other packages

*Used by*: the packages that work with binary data, such as `Compression`, `Graphics-Files`, `System-Hashing`, `Zinc-HTTP` and `Fuel-Core`.

I am part of the kernel that the bootstrap builds.
"
Class {
	#name : 'ManifestCollectionsNative',
	#superclass : 'PackageManifest',
	#category : 'Collections-Native-Manifest',
	#package : 'Collections-Native',
	#tag : 'Manifest'
}

{ #category : 'meta data' }
ManifestCollectionsNative class >> dependencies [
	^ #(#'Collections-Abstract' #Kernel #'Collections-Strings')
]

{ #category : 'meta-data - dependency analyser' }
ManifestCollectionsNative class >> manuallyResolvedDependencies [
	^ #(#'Collections-Streams')
]

{ #category : 'meta data' }
ManifestCollectionsNative class >> packageName [
	^ #'Collections-Native'
]
