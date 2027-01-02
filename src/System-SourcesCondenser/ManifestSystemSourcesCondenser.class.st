"
I make the .sources and .changes files smaller, by keeping only the last version of each method.

## Entry points

- `PharoSourcesCondenser condenseNewSources` moves the sources of all the methods to a new .sources file and empties the .changes file. The build of Pharo does it at the end.
- `PharoChangesCondenser condense` only rewrites the .changes file.

Both lose the former versions of the methods.
"
Class {
	#name : 'ManifestSystemSourcesCondenser',
	#superclass : 'PackageManifest',
	#category : 'System-SourcesCondenser-Manifest',
	#package : 'System-SourcesCondenser',
	#tag : 'Manifest'
}
