"
I hold the classes and methods of the kernel deprecated in Pharo 15. The others are in `Deprecated15`.
I will be removed in Pharo 19: the kernel keeps its deprecated code for four versions, the rest of the system for two.
"
Class {
	#name : 'ManifestDeprecated15Kernel',
	#superclass : 'PackageManifest',
	#category : 'Deprecated15-Kernel-Manifest',
	#package : 'Deprecated15-Kernel',
	#tag : 'Manifest'
}

{ #category : 'deprecation' }
ManifestDeprecated15Kernel class >> isDeprecated [

	^ true
]
