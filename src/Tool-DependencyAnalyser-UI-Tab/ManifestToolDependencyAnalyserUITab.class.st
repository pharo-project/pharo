"
I add a tab to the system browser, which shows the dependencies of the selected package.

*Depends on*: `NewTools-DependencyAnalyser`, which computes them, and `Calypso-Browser`, whose `ClyBrowserToolMorph` I subclass.
"
Class {
	#name : 'ManifestToolDependencyAnalyserUITab',
	#superclass : 'PackageManifest',
	#category : 'Tool-DependencyAnalyser-UI-Tab-Manifest',
	#package : 'Tool-DependencyAnalyser-UI-Tab',
	#tag : 'Manifest'
}
