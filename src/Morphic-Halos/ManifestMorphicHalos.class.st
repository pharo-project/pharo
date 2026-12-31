"
I hold the halo: the handles that appear around a morph to move, resize, rotate, copy, delete or inspect it. A click with Command on macOS, or Alt on the other platforms, opens it.
I also hold `SelectionMorph`, which selects several morphs with a rectangle.

- `HaloRootEventHandler` adds the halos to a world. Without it, the world has none.
- `HaloMorph` is the halo, and `HaloSpec` describes one of its handles.

*Depends on*: `Morphic-Core` and `Morphic-Widgets`. I extend `Morph` with the messages about halos, which a morph overrides to change its handles.

*Used by*: `Morphic-Desktop`.
"
Class {
	#name : 'ManifestMorphicHalos',
	#superclass : 'PackageManifest',
	#category : 'Morphic-Halos-Manifest',
	#package : 'Morphic-Halos',
	#tag : 'Manifest'
}
