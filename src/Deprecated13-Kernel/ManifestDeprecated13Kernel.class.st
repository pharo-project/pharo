"
I hold the classes and methods of the kernel deprecated in Pharo 13. The others are in `Deprecated13`.
I will be removed in Pharo 17: the kernel keeps its deprecated code for four versions, the rest of the system for two.
"
Class {
	#name : 'ManifestDeprecated13Kernel',
	#superclass : 'PackageManifest',
	#category : 'Deprecated13-Kernel-Manifest',
	#package : 'Deprecated13-Kernel',
	#tag : 'Manifest'
}

{ #category : 'testing' }
ManifestDeprecated13Kernel class >> isDeprecated [

	^ true
]
