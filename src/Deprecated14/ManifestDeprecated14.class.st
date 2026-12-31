"
I hold the classes and methods deprecated in Pharo 14, except those of the kernel, which are in `Deprecated14-Kernel`.
I will be removed in Pharo 16. The comment of `Deprecated15` says how these packages work.
"
Class {
	#name : 'ManifestDeprecated14',
	#superclass : 'PackageManifest',
	#category : 'Deprecated14-Manifest',
	#package : 'Deprecated14',
	#tag : 'Manifest'
}

{ #category : 'deprecation' }
ManifestDeprecated14 class >> isDeprecated [

	^ true
]
