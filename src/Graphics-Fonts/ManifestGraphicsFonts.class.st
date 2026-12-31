"
I hold the bitmap fonts and the fonts used by the system.

## Entry points

- `StandardFonts` answers and sets the font of each role: code, lists, menus, buttons, window titles.
- `StrikeFont` is a bitmap font. The characters are pictures in one large form, so it needs no external library.
- `FixedFaceFont` shows the same picture for each character, such as in a password field.

```smalltalk
StandardFonts codeFont
```

## Interactions with other packages

*Depends on*:
- `Fonts-Abstract` and `Text-Core`, for the superclass of the fonts and the text styles.
- `Graphics-Display Objects`, for the pictures of the characters.

*Used by*: `Morphic-Core`, `Morphic-Widgets`, `Settings-Graphics`, `Spec2-Adapters-Morphic` and `Morphic-Initialization`.

## Platform and loading

A text needs a default font. After my load, the baseline of the fonts installs Bitmap DejaVu Sans, read from `resources/fonts` in the repository, unless the image has a default font.
"
Class {
	#name : 'ManifestGraphicsFonts',
	#superclass : 'PackageManifest',
	#category : 'Graphics-Fonts-Manifest',
	#package : 'Graphics-Fonts',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestGraphicsFonts class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'System-Localization')
]
