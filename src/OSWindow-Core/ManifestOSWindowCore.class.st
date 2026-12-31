"
I open and control the windows of the operating system, whatever the library that creates them. I receive their events, and draw on them.
Morphic uses me to show the world of Pharo in a window.

## Entry points

- `OSWindow` is a window. `OSWindowAttributes` describes the one to create: title, size, icon.
- `OSEvent` is the superclass of the events: keyboard, mouse, touch, joystick and window. A window sends them to its `eventHandler`.
- `OSWindowRenderer` draws on a window: from a `Form`, with Athens or with OpenGL.
- `OSWorldRenderer` shows a Morphic world in a window, and `OSWindowMorphicEventHandler` turns the events into those of Morphic.

```smalltalk
OSWindow createWithAttributes: (OSWindowAttributes new
	title: 'My window';
	extent: 400 @ 300;
	yourself)
```

## Interactions with other packages

*Depends on*:
- `Morphic-Core`, for the world and its events. Morphic does not know me: it finds `OSWorldRenderer` among the subclasses of `AbstractWorldRenderer`.
- `Graphics-Display Objects`, for the forms drawn on the windows.
- `OSWindow-SDL2`, in `OSWorldRenderer`, to recover the windows of a saved image.

*Used by*: `OSWindow-SDL2`.

## Extension points

`OSWindowDriver` and `OSBackendWindow` are subclassed to use another windowing library. `OSWindow-SDL2` does it. `OSNullWindowDriver` opens no window, for the tests and the systems without screen.

## Platform and loading

The environment variable `PHARO_WINDOW_DRIVER` chooses the driver. Otherwise the first driver that suits the platform is used.
"
Class {
	#name : 'ManifestOSWindowCore',
	#superclass : 'PackageManifest',
	#category : 'OSWindow-Core-Manifest',
	#package : 'OSWindow-Core',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestOSWindowCore class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Tool-Profilers')
]
