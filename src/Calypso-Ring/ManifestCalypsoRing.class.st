"
I let Calypso browse code that is not installed in the image, described by a Ring model, such as the code of a commit.

## Entry points

`ClyRing2Environment` stands for the image in the queries of Calypso, over a `RGEnvironment`. The simplest way in is the extension `RGEnvironment>>#browse`.

## Interactions with other packages

*Depends on*:
- `Ring-Core`, for the model of the code, and `Ring-ChunkImporter`, to compile a class definition into it.
- `Calypso-SystemQueries` and `Calypso-SystemTools-FullBrowser`, to query and show it.

*Used by*: `Calypso-SystemPlugins-Monticello-Browser`, to browse the commits of Iceberg.

## Platform and loading

I am loaded by `BaselineOfCalypsoRing`, because neither Calypso nor Ring needs me.
"
Class {
	#name : 'ManifestCalypsoRing',
	#superclass : 'PackageManifest',
	#category : 'Calypso-Ring-Manifest',
	#package : 'Calypso-Ring',
	#tag : 'Manifest'
}
