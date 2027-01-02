"
I hold the commands on packages and their tags: add, rename, duplicate, remove, file out, or turn a tag into a package.

*Depends on*: `Calypso-Commands`, for the superclass of the commands, and `SystemCommands-RefactoringSupport`, for the window that duplicates a package.

*Used by*: `Calypso-SystemTools-FullBrowser`, `Calypso-SystemTools-Core` and the plugins of Calypso, which subclass `SycPackageCommand` or put my commands in their menus.
"
Class {
	#name : 'ManifestSystemCommandsPackageCommands',
	#superclass : 'PackageManifest',
	#category : 'SystemCommands-PackageCommands-Manifest',
	#package : 'SystemCommands-PackageCommands',
	#tag : 'Manifest'
}
