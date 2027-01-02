"
I prepare an image to be released or deployed.

- `ImageCleaner class>>#cleanUpForRelease` empties the caches and removes what is obsolete.
- `ImageCleaner class>>#cleanUpForProduction` also unloads the tests and the example packages. There is no way back.

The command `clean` does the same from a terminal, then saves the image:

```
pharo Pharo.image clean --release
```
"
Class {
	#name : 'ManifestToolImageCleaner',
	#superclass : 'PackageManifest',
	#category : 'Tool-ImageCleaner-Manifest',
	#package : 'Tool-ImageCleaner',
	#tag : 'Manifest'
}
