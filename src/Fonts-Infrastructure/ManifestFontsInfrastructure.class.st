"
I find a font from its description: a family name, a size, a weight and a slant.

## Entry points

- `LogicalFont` describes a font. It uses the real font that matches best, or a fallback family when the font is missing.
- `LogicalFontManager current` knows the font providers, and answers all the font families.

```smalltalk
LogicalFont familyName: 'Source Code Pro' pointSize: 10.
LogicalFontManager current allFamilies
```

## Interactions with other packages

*Depends on*: `Fonts-Abstract`, and `Text-Core` for the families made from a `TextStyle`.

*Used by*: `FreeType`, `Graphics-Fonts`, `Morphic-Widgets`, `Spec2-Adapters-Morphic` and `NewTools-FontChooser`.

## Extension points

`AbstractFontProvider`, `AbstractFontFamily` and `AbstractFontFamilyMember` are subclassed to add a source of fonts. `FreeType` does it for the font files.
"
Class {
	#name : 'ManifestFontsInfrastructure',
	#superclass : 'PackageManifest',
	#category : 'Fonts-Infrastructure-Manifest',
	#package : 'Fonts-Infrastructure',
	#tag : 'Manifest'
}
