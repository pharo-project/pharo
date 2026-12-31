"
I connect Athens and Morphic, in both directions: morphs that show an Athens drawing, and morphs drawn with Athens instead of the usual canvas.
I also hold a backend of Athens that draws with the Balloon engine, `AthensBalloonSurface`.

## Entry points

- `AthensSceneView` is a morph that shows an Athens drawing, with zoom and pan. `AthensInteractiveScene` lets the drawing handle the events too.
- `AthensWrapMorph` draws its submorphs with Athens.
- `AthensCanvasWrapper` is a Morphic canvas that draws on an Athens canvas.

```smalltalk
AthensSceneView new
	scene: [ :canvas |
		canvas surface clear: Color black.
		canvas setPaint: Color red.
		canvas drawShape: (0 @ 0 corner: 120 @ 100) ];
	openInWindow
```

## Interactions with other packages

*Depends on*:
- `Athens-Core`, `Athens-Cairo` and `Athens-Text`, to draw.
- `Morphic-Core` and `Morphic-Widgets`. I extend many of their morphs, border styles and fill styles with their way to draw on an Athens canvas.
- `FormCanvas-Core`, for the Balloon engine.

*Used by*: `Athens-Examples`.

## Extension points

A morph overrides `drawOnAthensCanvas:` to draw itself with Athens.
"
Class {
	#name : 'ManifestAthensMorphic',
	#superclass : 'PackageManifest',
	#category : 'Athens-Morphic-Manifest',
	#package : 'Athens-Morphic',
	#tag : 'Manifest'
}
