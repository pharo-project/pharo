"
I show in the browsers of Calypso how methods relate through inheritance: the abstract classes and methods in italic, and arrows beside the methods that override another one or are overridden.
I also hold the commands that open these related methods, such as `ClyShowOverridingMethodsCommand`.

## Interactions with other packages

*Depends on*: `Calypso-SystemPlugins-InheritanceAnalysis-Queries`, which finds these methods, and `Calypso-SystemTools-Core`.

## Design Rationale

My decorators only apply to the browsers where `ClyInheritanceAnalysisBrowserPlugin` is installed.
"
Class {
	#name : 'ManifestCalypsoSystemPluginsInheritanceAnalysisBrowser',
	#superclass : 'PackageManifest',
	#category : 'Calypso-SystemPlugins-InheritanceAnalysis-Browser-Manifest',
	#package : 'Calypso-SystemPlugins-InheritanceAnalysis-Browser',
	#tag : 'Manifest'
}
