"
I hold the colors. `Color` represents a color, creates it from its components or by name, mixes it, and converts it to and from the pixel values of each depth.
`ColorMap` tells how pixels change when they are copied between forms of different depths.

```smalltalk
Color red.
Color r: 0.2 g: 0.5 b: 0.9.
Color fromHexString: 'FF8800'
```

## Interactions with other packages

*Used by*: `Graphics-Display Objects`, `Athens-Core`, `Text-Core`, `Morphic-Core` and nearly every package that shows something.
I know nothing about forms, canvases or morphs. The packages that draw extend me with what they need.
"
Class {
	#name : 'ManifestColors',
	#superclass : 'PackageManifest',
	#category : 'Colors-Manifest',
	#package : 'Colors',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestColors class >> manuallyResolvedDependencies [
	^ #(#'Collections-Streams')
]

{ #category : 'code-critics' }
ManifestColors class >> ruleClassNameInSelectorRuleV1FalsePositive [
	^ #(#(#(#RGMetaclassDefinition #(#'Color class' #Color)) #'2021-10-04T22:19:47.752887+02:00') )
]
