"
I copy and combine pixels, with the primitives of the virtual machine. All that Pharo draws on a `Form` goes through me.

- `BitBlt` copies a rectangle of pixels from a form to another, with a rule that says how to combine them.
- `WarpBlt` does it with a rotation or a change of scale.
- `GrafPort` is the `BitBlt` that `FormCanvas` uses.
- `Bitmap` is the memory of the pixels.

## Interactions with other packages

*Depends on*: `Graphics-Display Objects`, for the forms. We need each other.

*Used by*: `Graphics-Display Objects`, `FormCanvas-Core`, `Graphics-Files`, `FreeType-Graphics`, and `Fuel-Core` to serialize the bitmaps.
Application code draws with a canvas, not with me.
"
Class {
	#name : 'ManifestGraphicsPrimitives',
	#superclass : 'PackageManifest',
	#category : 'Graphics-Primitives-Manifest',
	#package : 'Graphics-Primitives',
	#tag : 'Manifest'
}
