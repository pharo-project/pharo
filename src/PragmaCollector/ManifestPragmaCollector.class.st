"
I keep a collection of pragmas up to date: `PragmaCollector` listens to the changes of the methods and announces when a pragma that it wants is added, removed or updated.
To find pragmas once, use the class side of `Pragma` instead: I am only useful to follow them.

*Used by*: `System-Settings-Core`, to collect the declarations of settings.
"
Class {
	#name : 'ManifestPragmaCollector',
	#superclass : 'PackageManifest',
	#category : 'PragmaCollector-Manifest',
	#package : 'PragmaCollector',
	#tag : 'Manifest'
}
