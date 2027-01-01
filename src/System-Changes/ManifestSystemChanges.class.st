"
I read the versions of a method in the .sources and .changes files. Each version is a `ChangeRecord`.

## Entry points

`SourcesManager current changeRecordsFor: aMethod` answers the records of all the versions that the files still hold.

## Interactions with other packages

I extend `SourcesManager`, `NoSourcesManager` and `FilesSourcesManager`: the management of the files themselves is in `System-Sources-Files`.
For the history of the changes of an image, including those that were not saved, see `Epicea`.
"
Class {
	#name : 'ManifestSystemChanges',
	#superclass : 'PackageManifest',
	#category : 'System-Changes-Manifest',
	#package : 'System-Changes',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestSystemChanges class >> manuallyResolvedDependencies [

	^ #( #'OpalCompiler-Core' #'FileSystem-Disk' #'Collections-Abstract' )
]
