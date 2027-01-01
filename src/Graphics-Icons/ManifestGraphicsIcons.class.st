"
I hold the icon packs. `ThemeIcons current` is the pack in use, and answers an icon by name. When it changes, it announces `IconSetChanged`.

```smalltalk
ThemeIcons current iconNamed: #add
```

The icons come from the repository https://github.com/pharo-project/pharo-icon-packs, where each branch is a pack. I only read them from a file already on the disk: `IconPacks` downloads them.

*Used by*: `Spec2-Core` and `Morphic-Widgets`.
"
Class {
	#name : 'ManifestGraphicsIcons',
	#superclass : 'PackageManifest',
	#category : 'Graphics-Icons-Manifest',
	#package : 'Graphics-Icons',
	#tag : 'Manifest'
}
