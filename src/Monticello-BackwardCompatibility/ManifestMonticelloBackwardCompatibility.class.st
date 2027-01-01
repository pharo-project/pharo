"
I let Monticello read code that was exported by old versions of Pharo: the class side of the traits, once saved as a separate definition, and the old way to write the categories of a package.
Pharo does not write these definitions anymore. My classes are only there to read them, so do not use them in new code.

*Depends on*: `Monticello`, whose `MCDoItParser` I subclass, and `Monticello-Model`, for the definitions.
"
Class {
	#name : 'ManifestMonticelloBackwardCompatibility',
	#superclass : 'PackageManifest',
	#category : 'Monticello-BackwardCompatibility-Manifest',
	#package : 'Monticello-BackwardCompatibility',
	#tag : 'Manifest'
}
