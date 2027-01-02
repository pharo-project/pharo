"
I describe the keys to press for a shortcut: one key, a key with modifiers, a sequence of keys, or a choice that depends on the platform. `KMKeyCombination` is the superclass of all.
I extend `Character` and other classes to write them:

```smalltalk
$s meta.
$s meta shift.
$o meta , $w meta
```

`meta` is the Command key on macOS and the Control key on the other platforms.

*Used by*: `Morphic-Core`, `OSWindow-Core`, and all the packages that declare shortcuts.
"
Class {
	#name : 'ManifestKeymappingKeyCombinations',
	#superclass : 'PackageManifest',
	#category : 'Keymapping-KeyCombinations-Manifest',
	#package : 'Keymapping-KeyCombinations',
	#tag : 'Manifest'
}
