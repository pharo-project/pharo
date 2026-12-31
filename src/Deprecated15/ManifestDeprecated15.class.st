"
I hold the classes and methods deprecated in Pharo 15, except those of the kernel, which are in `Deprecated15-Kernel`.
I will be removed in Pharo 17.

## Design Rationale

- Deprecated code moves here from its package, mostly as extension methods, so that all the code of one version is removed at once.
- There are two packages for each version because PHEP-0004 gives two compatibility periods: deprecated code stays four versions when it belongs to the kernel, and two versions otherwise. The kernel is the set of packages of the bootstrap, given by `BaselineOfPharoBootstrap class>>#kernelPackageNames`.
- The names of these packages matter: `Deprecation` finds in them which period applies to a method.
"
Class {
	#name : 'ManifestDeprecated15',
	#superclass : 'PackageManifest',
	#category : 'Deprecated15-Manifest',
	#package : 'Deprecated15',
	#tag : 'Manifest'
}

{ #category : 'deprecation' }
ManifestDeprecated15 class >> isDeprecated [

	^ true
]
