"
I hold the tests of `ClassAnnotation`. I am deprecated like it, and will be removed with it in Pharo 16.
"
Class {
	#name : 'ManifestClassAnnotationTests',
	#superclass : 'PackageManifest',
	#category : 'ClassAnnotation-Tests-Manifest',
	#package : 'ClassAnnotation-Tests',
	#tag : 'Manifest'
}

{ #category : 'deprecation' }
ManifestClassAnnotationTests class >> isDeprecated [
	"ClassAnnotation is only used by the deprecated Commander 1 and Commander-Calypso-Compatibility, and will be removed with them in Pharo 16."

	^ true
]
