"
I draw on a `Form`: `FormCanvas` is the canvas that Morphic uses to draw its morphs, in memory or on the screen.
I also hold the Balloon engine, `BalloonEngine`, which draws polygons, curves and gradients with the primitives of the `B2DPlugin` of the virtual machine.

```smalltalk
| canvas |
canvas := FormCanvas extent: 100 @ 100.
canvas fillRectangle: (20 @ 20 corner: 80 @ 80) color: Color red.
canvas form
```

## Interactions with other packages

*Depends on*:
- `Graphics-Canvas`, for the abstract canvas.
- `Graphics-Display Objects` and `Graphics-Primitives`, for the forms and the copy of pixels.
- `Graphics-Transformations`, to draw through a transformation.

*Used by*: `Morphic-Core`, `Morphic-Widgets`, `OSWindow-Core`, whose `ScalingCanvas` draws on screens of high density, and `Athens-Morphic`, for the Balloon engine.
`Morphic-Core` and `Morphic-Widgets` also extend `FormCanvas`.
"
Class {
	#name : 'ManifestFormCanvasCore',
	#superclass : 'PackageManifest',
	#category : 'FormCanvas-Core-Manifest',
	#package : 'FormCanvas-Core',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestFormCanvasCore class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Transcript-NonInteractive')
]
