"
I show the comments of classes and packages as formatted Microdown in Calypso, and let the user switch between this view and the text to edit.

`BeautifulComments` holds the settings: show the comments formatted or as raw text, and what to do when a comment cannot be rendered.

## Interactions with other packages

*Depends on*: `Microdown` and `Microdown-RichTextComposer` to render the text, `Calypso-SystemTools-Core` and `Calypso-Browser` for the panes that I replace.

My tests are in my tag `Tests`, not in a package of their own.
"
Class {
	#name : 'ManifestBeautifulComments',
	#superclass : 'PackageManifest',
	#category : 'BeautifulComments-Manifest',
	#package : 'BeautifulComments',
	#tag : 'Manifest'
}
