"
I hold the classes and methods of the kernel deprecated in Pharo 14. The others are in `Deprecated14`.
I will be removed in Pharo 18: the kernel keeps its deprecated code for four versions, the rest of the system for two.
"
Class {
	#name : 'ManifestDeprecated14Kernel',
	#superclass : 'PackageManifest',
	#category : 'Deprecated14-Kernel-Manifest',
	#package : 'Deprecated14-Kernel',
	#tag : 'Manifest'
}

{ #category : 'deprecation' }
ManifestDeprecated14Kernel class >> isDeprecated [

	^ true
]
