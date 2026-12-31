"
I convert code between the Ring model and Monticello, in both directions. The code of a repository can so be browsed without loading it.

- `asRingEnvironmentWith:`, sent to a Tonel or FileTree repository with names of packages, answers an `RGEnvironment` that holds them.
- `asMCSnapshot`, sent to an `RGPackage`, answers its Monticello snapshot.

## Interactions with other packages

*Depends on*: `Ring-Core`, `Monticello-Model` and the packages of the Tonel and FileTree repositories. I only add methods to their classes.

*Used by*: `Calypso-Ring` and `Ring-Core`, through these methods.
"
Class {
	#name : 'ManifestRingMonticello',
	#superclass : 'PackageManifest',
	#category : 'Ring-Monticello-Manifest',
	#package : 'Ring-Monticello',
	#tag : 'Manifest'
}
