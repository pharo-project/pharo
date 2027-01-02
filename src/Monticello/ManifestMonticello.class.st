"
I hold Monticello, which versions packages: it takes a snapshot of a package, compares and merges snapshots, saves them in repositories and loads them.
Iceberg now does the versioning of Pharo projects with git, but still loads the code through me.

## Entry points

- `MCWorkingCopy` is a package loaded in the image, with its ancestry. It knows if the package was modified.
- `MCVersion` is a saved state of a package, and `MCSnapshot` its content, a list of definitions.
- `MCPackageLoader` changes the image to match a snapshot, and `MCVersionLoader` loads versions with their dependencies.
- `MCPatch` is the difference between two snapshots, and `MCThreeWayMerger` merges two of them.
- `MCRepository` is a place where versions are saved. `MCCacheRepository` keeps the ones already downloaded.

## Interactions with other packages

*Depends on*: `Monticello-Model`, for the definitions of the classes and methods.

*Used by*:
- `Metacello-Core`, to load the packages of a project.
- Iceberg, to compare and load code.
- `MonticelloFileTree-Core`, `MonticelloTonel-Core` and `MonticelloRemoteRepositories`, for other formats and places.

## Extension points

- `MCRepository` is subclassed to save versions elsewhere, `MCDirectoryRepository` for another format of files.
- `MCReader` and `MCWriter` are subclassed to read and write another format.
- `MCDoItParser` is subclassed to read an expression of a source file as a definition. `Monticello-BackwardCompatibility` reads old code this way.

## Platform and loading

The bootstrap loads me in binary form. `MonticelloBootstrap` then loads all the packages again, to give the image its source code and its working copies.
"
Class {
	#name : 'ManifestMonticello',
	#superclass : 'PackageManifest',
	#category : 'Monticello-Manifest',
	#package : 'Monticello',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestMonticello class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#Jobs #'Random-Core' #'Zinc-Resource-Meta-Core' #'System-Support')
]
