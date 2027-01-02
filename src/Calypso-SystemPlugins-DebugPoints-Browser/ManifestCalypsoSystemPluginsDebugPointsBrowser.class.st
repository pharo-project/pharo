"
I let the user add breakpoints and watchpoints from the browsers of Calypso, on a method, on a part of its code, or on the accesses to a variable.

## Entry points

- `ClyDebuggingPointsCommand` is the superclass of the commands on code.
- `ClyDebugVariableCommand` is the superclass of the commands on variables.

## Interactions with other packages

*Depends on*:
- `DebugPoints`, which defines the debug points and installs them.
- `DebugPoints-Tools`, whose `DebugPointIconStyler` shows the debug points in the code editor.
- `Calypso-SystemPlugins-Reflectivity-Browser`, which shows the methods that have one.
"
Class {
	#name : 'ManifestCalypsoSystemPluginsDebugPointsBrowser',
	#superclass : 'PackageManifest',
	#category : 'Calypso-SystemPlugins-DebugPoints-Browser-Manifest',
	#package : 'Calypso-SystemPlugins-DebugPoints-Browser',
	#tag : 'Manifest'
}
