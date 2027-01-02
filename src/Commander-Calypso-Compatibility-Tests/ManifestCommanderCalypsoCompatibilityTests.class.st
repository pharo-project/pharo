"
I hold the tests of `Commander-Calypso-Compatibility`: the deprecated class annotations of Calypso must still work, and `ClyCommandDeclarationGenerator` must convert them into declarations with the `<calypsoCommands>` pragma.
I will be removed with that package, in Pharo 16.
"
Class {
	#name : 'ManifestCommanderCalypsoCompatibilityTests',
	#superclass : 'PackageManifest',
	#category : 'Commander-Calypso-Compatibility-Tests-Manifest',
	#package : 'Commander-Calypso-Compatibility-Tests',
	#tag : 'Manifest'
}

{ #category : 'deprecation' }
ManifestCommanderCalypsoCompatibilityTests class >> isDeprecated [
	"Commander v1 is deprecated and will be removed in Pharo 16."

	^ true
]
