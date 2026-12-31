"
I hold the quality rules that apply to one tool or to the architecture of Pharo, and not to any Pharo code. The rules for all code are in `General-Rules`.

`PharoBootstrapRule` is the one to know: it reports a package of the bootstrap that depends on a package outside it.

## Interactions with other packages

*Depends on*: `Renraku` for the framework, `BaselineOfKernel` for the list of the packages of the bootstrap, and `NewTools-DependencyAnalyser` to compute their dependencies.
"
Class {
	#name : 'ManifestSpecificRules',
	#superclass : 'PackageManifest',
	#category : 'Specific-Rules-Manifest',
	#package : 'Specific-Rules',
	#tag : 'Manifest'
}
