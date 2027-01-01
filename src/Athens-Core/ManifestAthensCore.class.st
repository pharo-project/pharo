"
I hold Athens, a vector graphics API: surfaces, canvases, shapes, paths, paints and coordinate transformations.
I am mostly abstract. A backend gives the classes that draw: `Athens-Cairo` with the Cairo library, and `Athens-Morphic` with the Balloon engine.

## Entry points

- `AthensSurface` is what we draw on. It creates the paints and the paths.
- `AthensCanvas` receives the drawing messages, such as `setPaint:` and `drawShape:`.
- `AthensSimplePathBuilder` builds paths that do not depend on a backend.

The comment of `Athens-Cairo` has an example.

## Interactions with other packages

*Depends on*: `Colors`, for the colors used as paints.

*Used by*: `Athens-Cairo`, `Athens-Morphic`, `ColorPicker` and the `Roassal` packages.

## Extension points

A backend subclasses `AthensSurface`, `AthensCanvas` and the classes of the paints and paths.
"
Class {
	#name : 'ManifestAthensCore',
	#superclass : 'PackageManifest',
	#category : 'Athens-Core-Manifest',
	#package : 'Athens-Core',
	#tag : 'Manifest'
}
