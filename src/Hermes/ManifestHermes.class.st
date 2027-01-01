"
I load packages in binary form: classes, traits and methods that are already compiled. The bootstrap of Pharo needs me because its first image has no compiler.

## Entry points

- `BasicHermesTool load: aCollectionOfFileNames` installs `.hermes` files, in the order they are given.
- `HEInstaller` installs one package, an `HEPackage` read by `HEBinaryReader`. It fails when an element already exists.

## Interactions with other packages

*Depends on*: `Kernel` and `Kernel-CodeModel` first. I use as little as possible, because all that I need must be in the first image.

*Used by*: the bootstrap, and `Hermes-Extensions`, which adds the options and the command `loadHermes`.

*Must not depend on*:
- The compiler: I load it.
- `Traits`, for the same reason.

## Platform and loading

The code that writes the `.hermes` files is not in Pharo. It is in the package `Hermes-Exporter` of the repository of Hermes, https://github.com/pharo-project/hermes, and only the image that runs the bootstrap loads it.
A `.hermes` file holds no source code. The bootstrap loads it again later, with Monticello.
"
Class {
	#name : 'ManifestHermes',
	#superclass : 'PackageManifest',
	#category : 'Hermes-Manifest',
	#package : 'Hermes',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestHermes class >> manuallyResolvedDependencies [

	^ #( #Files #'Collections-Abstract' )
]
