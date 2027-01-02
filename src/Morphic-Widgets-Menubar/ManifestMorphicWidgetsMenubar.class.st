"
I hold the menubar at the top of the world of Pharo. I build it from the methods with the pragma `<worldMenu>`, and build it again when one of them changes.
`MenubarMorph` is the entry point. Its comment says how to hide it and how to use another pragma.

*Used by*: `Morphic-Initialization` and the settings of Pharo.
"
Class {
	#name : 'ManifestMorphicWidgetsMenubar',
	#superclass : 'PackageManifest',
	#category : 'Morphic-Widgets-Menubar-Manifest',
	#package : 'Morphic-Widgets-Menubar',
	#tag : 'Manifest'
}
