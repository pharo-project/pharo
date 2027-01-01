"
I am the backend of `Athens-Core` that draws with the Cairo library, called through `UnifiedFFI`.

## Entry points

- `AthensCairoSurface` draws in memory. `asForm` answers the result as a `Form`.
- `AthensCairoPDFSurface` and `AthensCairoSVGSurface` draw into a file.
- `CairoLibrary` finds the external library.

```smalltalk
| surface |
surface := AthensCairoSurface extent: 100 @ 100.
surface drawDuring: [ :canvas |
	surface clear: Color white.
	canvas setPaint: Color red.
	canvas drawShape: (20 @ 20 corner: 80 @ 80) ].
surface asForm
```

## Interactions with other packages

*Depends on*:
- `Athens-Core`, for the API I implement.
- `UnifiedFFI`, for the calls to Cairo.
- `Graphics-Display Objects`, for the forms that surfaces are converted from and to.

*Used by*: `Roassal`, `Athens-Morphic`, `Athens-Text`, `Hiedra`, and `OSWindow-SDL2` to draw in a window.
"
Class {
	#name : 'ManifestAthensCairo',
	#superclass : 'PackageManifest',
	#category : 'Athens-Cairo-Manifest',
	#package : 'Athens-Cairo',
	#tag : 'Manifest'
}
