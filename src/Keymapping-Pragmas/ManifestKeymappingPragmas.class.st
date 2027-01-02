"
I let a class declare its shortcuts in a class method with the pragma `<keymap>`. The method receives a `KMBuilder`, names each shortcut and gives its category, its default keys and its action.
I listen to the changes of the system: when such a method changes, the shortcuts are built again.

*Depends on*: `Keymapping-Core`, for the repository of shortcuts that I fill, and `MenuRegistration`, whose menu items can have a shortcut.

`PluggableButtonMorph`, in `Morphic-Widgets`, has an example of such a method.
"
Class {
	#name : 'ManifestKeymappingPragmas',
	#superclass : 'PackageManifest',
	#category : 'Keymapping-Pragmas-Manifest',
	#package : 'Keymapping-Pragmas',
	#tag : 'Manifest'
}
