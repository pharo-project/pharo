"
I hold what Morphic needs to describe a drawing without knowing where it goes: `Canvas`, the abstract canvas that a morph receives to draw itself, and `FillStyle`, a way to fill a shape with a color, a gradient or an image.
The canvas that draws on a form is in `FormCanvas-Core`.

## Interactions with other packages

*Depends on*: `Graphics-Display Objects` and `Colors`.

*Used by*: `FormCanvas-Core`, `Morphic-Core`, `Morphic-Widgets` for its themes, `Athens-Morphic` and `Spec2-Adapters-Morphic`.

## Extension points

- `Canvas` is subclassed to draw on another target.
- `PluggableCanvas` is subclassed to change the drawings before they reach another canvas, as `ClippingCanvas` does.
- `FillStyle` is subclassed to fill in another way.
"
Class {
	#name : 'ManifestGraphicsCanvas',
	#superclass : 'PackageManifest',
	#category : 'Graphics-Canvas-Manifest',
	#package : 'Graphics-Canvas',
	#tag : 'Manifest'
}
