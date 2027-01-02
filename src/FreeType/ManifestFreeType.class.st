"
I read and measure the fonts stored in files, such as the TrueType fonts, with the FreeType library called through `UnifiedFFI`.

## Entry points

- `FreeTypeFontProvider current` finds the font files, on the system or in a directory, and gives their families to the `LogicalFontManager`.
- `FreeTypeFont` is a font read from a file. Get one with a `LogicalFont`, not directly.
- `FreeTypeSettings` holds how the characters are drawn, such as the anti-aliasing.
- `FT2FFILibrary` finds the external library. The classes with the prefix `FT` map its structures.

```smalltalk
FreeTypeFontProvider current updateFromSystem
```

## Interactions with other packages

*Depends on*:
- `UnifiedFFI`, for the calls to the library.
- `Fonts-Infrastructure`, whose font providers and families I implement.
- `EmbeddedFreeType`, for the fonts stored in the image. We need each other.
- `FreeType-Graphics`, to draw the characters. The dependency is hidden: it extends my classes, and the baseline always loads it with me.

*Used by*: `EmbeddedFreeType`, `FreeType-Graphics`, `Athens-Text`, `Athens-Morphic` and `NewTools-FontChooser`.
"
Class {
	#name : 'ManifestFreeType',
	#superclass : 'PackageManifest',
	#category : 'FreeType-Manifest',
	#package : 'FreeType',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestFreeType class >> ruleLiteralArrayContainsSuspiciousTrueFalseOrNilRuleV1FalsePositive [
	^ #(#(#(#RGMetaclassDefinition #(#'ManifestFreeType class' #ManifestFreeType)) #'2022-09-02T11:20:02.557122+02:00') )
]

{ #category : 'code-critics' }
ManifestFreeType class >> ruleLongMethodsRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#FT2Face #loadFields #false)) #'2022-09-02T08:43:03.073154+02:00') #(#(#RGMethodDefinition #(#FreeTypeCache #atFont:charCode:type:ifAbsentPut: #false)) #'2022-09-02T09:26:55.843044+02:00') )
]

{ #category : 'code-critics' }
ManifestFreeType class >> ruleMissingSuperSendsRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#FT2Handle #initialize #false)) #'2022-09-02T08:32:16.460846+02:00') )
]

{ #category : 'code-critics' }
ManifestFreeType class >> ruleUtilityMethodsRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#FreeTypeExternalMemory #primCopyToExternalMemory: #false)) #'2022-09-02T08:45:14.82839+02:00') )
]
