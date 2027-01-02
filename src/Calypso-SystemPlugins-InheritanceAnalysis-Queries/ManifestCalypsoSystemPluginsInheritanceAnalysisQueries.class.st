"
I find how the methods relate through inheritance: which are abstract, override another one, are overridden, or are still to implement.
I add the method groups ""abstract"", ""overrides"", ""overridden"" and ""should be implemented"" to the browsers of Calypso.
`Calypso-SystemPlugins-InheritanceAnalysis-Browser` changes how they look.

## Entry points

- `ClyInheritanceAnalysisEnvironmentPlugin` marks the classes and methods, and announces when a change in a class changes the state of the methods of another one.
- `ClyOverridingMethodsQuery`, `ClyOverriddenMethodsQuery`, `ClyAbstractMethodsQuery` and `ClyUnimplementedMethodsQuery` find the methods in a scope.
"
Class {
	#name : 'ManifestCalypsoSystemPluginsInheritanceAnalysisQueries',
	#superclass : 'PackageManifest',
	#category : 'Calypso-SystemPlugins-InheritanceAnalysis-Queries-Manifest',
	#package : 'Calypso-SystemPlugins-InheritanceAnalysis-Queries',
	#tag : 'Manifest'
}
