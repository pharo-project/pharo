"
I hold the images in memory. `Form` is a rectangle of pixels: an icon, a picture, the content of a window or a character of a bitmap font.

## Entry points

- `Form`, and `ColorForm` when the pixels are indexes in a table of colors.
- `FormSet` holds the same image at several scales, for the screens of high density.
- `Cursor` is the image of the mouse pointer.
- `Screenshot` takes a picture of the screen, or of an area that the user selects.
- `Margin` is the space around a rectangle.

## Interactions with other packages

*Depends on*:
- `Graphics-Primitives`, to copy the pixels. We need each other.
- `Colors`.

*Used by*: `Graphics-Files`, `Graphics-Canvas`, `FormCanvas-Core`, `Graphics-Fonts`, `Morphic-Core` and `OSWindow-Core`.
"
Class {
	#name : 'ManifestGraphicsDisplayObjects',
	#superclass : 'PackageManifest',
	#category : 'Graphics-Display Objects-Manifest',
	#package : 'Graphics-Display Objects',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestGraphicsDisplayObjects class >> manuallyResolvedDependencies [
	^ #( #'Collections-Streams')
]
