"
I keep the results of the tests that were run, and find which test covers a class or a method.
I add the method groups ""failed tests"" and ""expected failures"" to the browsers of Calypso.
`Calypso-SystemPlugins-SUnit-Browser` shows the results and runs the tests.

## Entry points

- `ClySUnitEnvironmentPlugin` adds the results of the tests to the packages, classes and methods.
- `ClyTestedEnvironmentPlugin` links the classes and methods to the tests that cover them.

## Interactions with other packages

*Depends on*: `SUnit-Core`, whose test results I read.
"
Class {
	#name : 'ManifestCalypsoSystemPluginsSUnitQueries',
	#superclass : 'PackageManifest',
	#category : 'Calypso-SystemPlugins-SUnit-Queries-Manifest',
	#package : 'Calypso-SystemPlugins-SUnit-Queries',
	#tag : 'Manifest'
}
