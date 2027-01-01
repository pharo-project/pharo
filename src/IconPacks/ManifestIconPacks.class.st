"
I download icon packs from https://github.com/pharo-project/pharo-icon-packs, and let the user choose one. The icons themselves are held by `Graphics-Icons`.

- `ThemeIcons loadDefault` downloads the default pack. The baseline of the IDE does it.
- `SpIconPacksFetchPresenter open` lists the packs, to download and compare them.

I am separate from `Graphics-Icons` because I need the network and Spec.
"
Class {
	#name : 'ManifestIconPacks',
	#superclass : 'PackageManifest',
	#category : 'IconPacks-Manifest',
	#package : 'IconPacks',
	#tag : 'Manifest'
}
