"
I set up Morphic at the end of the build of a Pharo image: fonts, theme, shortcuts, taskbar, menubar and settings. Then I start its user interface.
The bootstrap runs `MorphicInitialization initializeEnvironment` once, after the load of Pharo, and saves the image. The load of a package never starts the user interface.

*Depends on*: all the parts of the desktop, such as `Morphic-Desktop`, `Morphic-Widgets-Taskbar`, `Morphic-Widgets-Menubar`, `EmbeddedFreeType` and `Settings-Polymorph`. That is why I am a separate package: no other package but my tests uses me.
"
Class {
	#name : 'ManifestMorphicInitialization',
	#superclass : 'PackageManifest',
	#category : 'Morphic-Initialization-Manifest',
	#package : 'Morphic-Initialization',
	#tag : 'Manifest'
}
