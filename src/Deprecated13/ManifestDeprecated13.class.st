"
I hold the classes and methods deprecated in Pharo 13, except those of the kernel, which are in `Deprecated13-Kernel`.
I will be removed in Pharo 15. The comment of `Deprecated15` says how these packages work.
"
Class {
	#name : 'ManifestDeprecated13',
	#superclass : 'PackageManifest',
	#category : 'Deprecated13-Manifest',
	#package : 'Deprecated13',
	#tag : 'Manifest'
}

{ #category : 'testing' }
ManifestDeprecated13 class >> isDeprecated [

	^ true
]
