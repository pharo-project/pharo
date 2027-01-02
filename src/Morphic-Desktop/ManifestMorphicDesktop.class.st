"
I make a world the desktop of Pharo: the menu of the world, the quit dialog, the selection with a rectangle, and the files dropped from the operating system.

## Entry points

- `DesktopWorldMorph` is a world with all the behavior of the desktop.
- `DesktopRootEventHandler` adds the menus and the selection to a world.
- `ExternalDropHandler` says what to do with a dropped file.
- `MorphicWindowManager` opens each window of Pharo in its own window of the operating system, with a taskbar.

## Interactions with other packages

*Depends on*: `Morphic-Core`, `Morphic-Widgets`, `Morphic-Halos`, `Morphic-Widgets-Taskbar` and `Growl`, which I assemble, and `System-FileRegistry`, for the actions on the dropped files.

*Used by*: `Morphic-Initialization`, which creates the world of Pharo.
An application that opens windows does not need me: `Morphic-Widgets` is enough.
"
Class {
	#name : 'ManifestMorphicDesktop',
	#superclass : 'PackageManifest',
	#category : 'Morphic-Desktop-Manifest',
	#package : 'Morphic-Desktop',
	#tag : 'Manifest'
}
