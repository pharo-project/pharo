"
I let the code written for the former message browser of Pharo open the query browser of Calypso.
`ClyOldMessageBrowserAdapter` has the interface of the former browser, that callers reach with `Smalltalk tools messageList`, and gives the list of methods to `ClyQueryBrowserMorph`.

## Interactions with other packages

*Depends on*: `Calypso-SystemTools-QueryBrowser`.
"
Class {
	#name : 'ManifestCalypsoSystemToolsOldToolCompatibillity',
	#superclass : 'PackageManifest',
	#category : 'Calypso-SystemTools-OldToolCompatibillity-Manifest',
	#package : 'Calypso-SystemTools-OldToolCompatibillity',
	#tag : 'Manifest'
}
