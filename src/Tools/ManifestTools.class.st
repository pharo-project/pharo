"
I hold the messages that open a tool on an object, such as `Object>>#browse`, `Object>>#inspect` and `Package>>#browse`, and the model of the projects of the image.

- `ProjectManager` finds the projects: Pharo has no object for them, so a project is what a baseline loads.
- `KeyPrinterMorph` shows the code of the keys that are pressed.

*Used by*: `Calypso-SystemTools-FullBrowser` and `Calypso-SystemQueries`, to group the packages by project.

I do not hold the tools themselves: they come from `Tool-Registry`.
"
Class {
	#name : 'ManifestTools',
	#superclass : 'PackageManifest',
	#category : 'Tools-Manifest',
	#package : 'Tools',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestTools class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Transcript-NonInteractive')
]
