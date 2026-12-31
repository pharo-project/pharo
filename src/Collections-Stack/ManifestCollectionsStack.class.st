"
I hold `Stack`, a collection that gives back first the last element added.

I am not part of the kernel that the bootstrap builds: `BaselineOfCompiler` loads me, because `OpalCompiler-Core` uses me.
"
Class {
	#name : 'ManifestCollectionsStack',
	#superclass : 'PackageManifest',
	#category : 'Collections-Stack-Manifest',
	#package : 'Collections-Stack',
	#tag : 'Manifest'
}

{ #category : 'meta data' }
ManifestCollectionsStack class >> dependencies [
	^ #(#'Collections-Sequenceable')
]

{ #category : 'meta data' }
ManifestCollectionsStack class >> packageName [
	^ #'Collections-Stack'
]
