"
I describe code as data: a definition for each class, trait, method and package organization, which can be compared, sorted and saved.
I neither read files nor know the versions: this is the job of `Monticello`.

## Entry points

- `MCDefinition` is the superclass of the definitions, such as `MCClassDefinition`, `MCTraitDefinition`, `MCMethodDefinition` and `MCOrganizationDefinition`.
- `asClassDefinition`, sent to a class or a trait, and `asMCMethodDefinition`, sent to a compiled method, answer their definition.
- `MCScriptDefinition` is a script of the package, run before or after it is loaded or removed.

## Interactions with other packages

*Depends on*: `OpalCompiler-Core`, to compile a method when its definition is loaded.

*Used by*: `Monticello`, the formats of files `MonticelloTonel-Core` and `MonticelloFileTree-Core`, `Ring-Monticello`, which converts Ring models, and Iceberg.
"
Class {
	#name : 'ManifestMonticelloModel',
	#superclass : 'PackageManifest',
	#category : 'Monticello-Model-Manifest',
	#package : 'Monticello-Model',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestMonticelloModel class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'OpalCompiler-Core' #'Collections-Abstract' #'Collections-Streams' #'System-Support' #'Shift-ClassBuilder')
]
