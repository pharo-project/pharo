"
I browse code that is in a file and not in the image, without loading it.

- `ExternalBrowser` shows the packages, classes and methods of a file, as a code browser does.
- `ExternalChangesBrowser` shows the list of changes of a `.cs`, `.st` or `.changes` file, and can file them in.

Both are proposed when the user drops such a file on the image.

*Depends on*: `CodeImport` and `Ring-OldChunkImporter`, to read the files, and `System-FileRegistry`, to be proposed for them.
"
Class {
	#name : 'ManifestToolExternalBrowser',
	#superclass : 'PackageManifest',
	#category : 'Tool-ExternalBrowser-Manifest',
	#package : 'Tool-ExternalBrowser',
	#tag : 'Manifest'
}
