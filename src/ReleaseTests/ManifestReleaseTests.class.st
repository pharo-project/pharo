"
I check the image as a whole, not a package: no undeclared variable, no message sent but not implemented, no halt, no empty package, conventions on protocols and test classes, startup order.
I must run in the image to release, with everything loaded. A failure here often comes from another package.
`ImageCleaner` does not unload me when it removes the tests of the image.
"
Class {
	#name : 'ManifestReleaseTests',
	#superclass : 'PackageManifest',
	#category : 'ReleaseTests-Manifest',
	#package : 'ReleaseTests',
	#tag : 'Manifest'
}
