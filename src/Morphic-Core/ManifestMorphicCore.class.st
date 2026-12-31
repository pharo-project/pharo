"
I hold the base of Morphic, the graphical framework of Pharo: the morphs, their events, their layouts, their borders, and the world that shows them.
The widgets are in `Morphic-Widgets`, and the desktop of Pharo in `Morphic-Desktop`.

## Entry points

- `Morph` is a graphical object. It holds other morphs, draws itself on a canvas and handles events.
- `WorldMorph` is the root of the tree of morphs. `WorldState` runs its cycle: handle the events, step the animations and draw what changed.
- `HandMorph` is the mouse pointer. It dispatches the events and carries the dragged morphs.
- `MorphicUIManager` owns the process that runs Morphic.

```smalltalk
Morph new
	color: Color red;
	openInWorld
```

All that changes an open morph must run in the process of Morphic. From another process, send `defer:` to the world.

## Interactions with other packages

*Depends on*:
- `FormCanvas-Core` and `Graphics-Canvas`, to draw.
- `Graphics-Transformations`, for the position of the events and the rotated morphs.
- The `Keymapping-*` packages, for the shortcuts.
- `UIManager`, to become the user interface of the system.

*Used by*: `Morphic-Widgets` and all the other packages of Morphic, `OSWindow-Core`, `Spec2-Adapters-Morphic` and `Calypso-Browser`.

*Must not depend on*:
- `Morphic-Widgets`: I must load alone, for an application with plain morphs only. The widgets add their services to me by extension methods.
- The desktop: the menu of the world, the halos and the keys of the taskbar are added to a world by `addRootEventHandler:`.
- The debuggers, as the comment of `BaselineOfUIManager` says.

## Extension points

- `Morph` is subclassed for each new graphical object.
- `MorphRootEventHandler` is subclassed to take events before the morphs of a world.
- `LayoutPolicy` is subclassed to place the submorphs, and `BorderStyle` to draw a border.
- `AbstractWorldRenderer` is subclassed to show the world somewhere. `OSWindow-Core` does it in a window of the operating system, and my `NullWorldRenderer` is used without window.
"
Class {
	#name : 'ManifestMorphicCore',
	#superclass : 'PackageManifest',
	#category : 'Morphic-Core-Manifest',
	#package : 'Morphic-Core',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestMorphicCore class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'System-Model')
]
