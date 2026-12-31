"
I run an action when an object is garbage collected, such as closing the file or the socket that it held.

## Entry points

`FinalizationRegistry default` holds the objects to follow and their finalizers. It is based on ephemerons.

## Interactions with other packages

*Used by*: the packages that hold external resources, such as `Files`, `FileSystem-Disk`, `Network-Kernel`, `Zodiac-Core` and `UnifiedFFI`.

## Platform and loading

I am loaded by the bootstrap. `FinalizationProcess` runs the finalizers in its own process, and restarts it when the image starts.
"
Class {
	#name : 'ManifestSystemFinalization',
	#superclass : 'PackageManifest',
	#category : 'System-Finalization-Manifest',
	#package : 'System-Finalization',
	#tag : 'Manifest'
}
