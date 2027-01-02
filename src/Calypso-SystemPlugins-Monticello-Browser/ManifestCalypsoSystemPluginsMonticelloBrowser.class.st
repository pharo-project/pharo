"
I link Calypso and Iceberg: open Calypso on the code of a commit, a package or a repository from the windows of Iceberg, and commit a package or see the versions of a method from Calypso.
I work with Iceberg and not with Monticello, despite my name.

## Interactions with other packages

*Depends on*:
- `Iceberg` and `Iceberg-TipUI`, whose windows I extend with my commands.
- `Ring-Core` and `Calypso-Ring`, to browse code that is not installed in the image. I also add `RGEnvironment>>#writeIntoFileTree:`, which uses a writer of Iceberg.

## Platform and loading

I am in my own group of the baseline of Calypso, `IcebergSupport`, because I need Iceberg and the rest of Calypso does not.
"
Class {
	#name : 'ManifestCalypsoSystemPluginsMonticelloBrowser',
	#superclass : 'PackageManifest',
	#category : 'Calypso-SystemPlugins-Monticello-Browser-Manifest',
	#package : 'Calypso-SystemPlugins-Monticello-Browser',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestCalypsoSystemPluginsMonticelloBrowser class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#ScriptingExtensions)
]
