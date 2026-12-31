"
I hold the settings of the appearance of the image: the theme, the background and logo of the desktop, the windows, the menus, the halos.
`PolymorphSystemSettings` also gives the values themselves: `Morphic-Initialization` reads it to prepare the desktop, so I am more than a page of the settings browser.
"
Class {
	#name : 'ManifestSettingsPolymorph',
	#superclass : 'PackageManifest',
	#category : 'Settings-Polymorph-Manifest',
	#package : 'Settings-Polymorph',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestSettingsPolymorph class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'System-Localization')
]
