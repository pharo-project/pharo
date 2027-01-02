"
I am the registry of what the image can do with a file, by its extension. File browsers ask me for the actions to propose, such as opening an image or extracting an archive.

## Entry points

`FileServices class>>#itemsForFile:` answers the services of a file, as `FileServiceEntry` objects, and `FileServices class>>#itemsForDirectory:` those of a directory.

## Interactions with other packages

*Used by*: `Tool-ExternalBrowser` and `MonticelloFileServices`, and tools of NewTools.

## Extension points

A class provides services with a class method `fileReaderServicesForFile:suffix:` marked with the pragma `<fileService>`, which answers a collection of `FileServiceEntry`. For the directories, the method is `fileReaderServicesForDirectory:` with the pragma `<directoryService>`.
"
Class {
	#name : 'ManifestSystemFileRegistry',
	#superclass : 'PackageManifest',
	#category : 'System-FileRegistry-Manifest',
	#package : 'System-FileRegistry',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestSystemFileRegistry class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Collections-Streams' #'FileSystem-Core')
]
