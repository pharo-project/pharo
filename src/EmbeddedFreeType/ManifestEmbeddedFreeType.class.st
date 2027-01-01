"
I hold TrueType fonts stored in the code of the image, so that Pharo shows the same fonts on every machine: Source Code Pro for the code and Source Sans Pro for the rest.

- `EmbeddedFreeTypeFontInstaller` gives these fonts to the `FreeTypeFontProvider`.
- `SourceCodeFonts` makes them the fonts of the system.

## Interactions with other packages

*Depends on*: `FreeType`, to read the fonts. We need each other: its provider asks me for the embedded fonts.

*Used by*: `Morphic-Initialization`, which sets the default fonts of Pharo.

## Extension points

`EmbeddedFreeTypeFontDescription` is subclassed to embed another font. A subclass answers the content of the font file.
"
Class {
	#name : 'ManifestEmbeddedFreeType',
	#superclass : 'PackageManifest',
	#category : 'EmbeddedFreeType-Manifest',
	#package : 'EmbeddedFreeType',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestEmbeddedFreeType class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Zinc-Character-Encoding-Core')
]
