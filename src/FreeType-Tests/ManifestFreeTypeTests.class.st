"
I hold the tests of `FreeType`, those of `LogicalFontManager`, which is in `Fonts-Infrastructure`, and a test of the drawing of Rubric texts from several processes.
They need the FreeType library.
"
Class {
	#name : 'ManifestFreeTypeTests',
	#superclass : 'PackageManifest',
	#category : 'FreeType-Tests-Manifest',
	#package : 'FreeType-Tests',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestFreeTypeTests class >> ruleLongMethodsRuleV1FalsePositive [
	^ #(#(#(#RGClassDefinition #(#FreeTypeCacheTest)) #'2022-09-02T00:12:14.694417+02:00') )
]
