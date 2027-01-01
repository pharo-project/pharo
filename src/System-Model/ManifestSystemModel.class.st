"
I hold the former way to make a model that others observe: an object tells that it changed with `changed:`, and each of its dependents receives `update:`. I also hold the deep copy of objects.

## Entry points

- `Model` keeps its dependents in an instance variable. Other objects can have dependents too, but `DependentsManager` keeps them in a global table, which is slower.
- `Object>>#veryDeepCopy` copies a tree of objects, with `DeepCopier`.

## Interactions with other packages

*Used by*: `Morphic-Widgets`, `NewValueHolder-Core` and `Spec2-Core`.

For new code, prefer the announcements of `Announcements-Core`.
"
Class {
	#name : 'ManifestSystemModel',
	#superclass : 'PackageManifest',
	#category : 'System-Model-Manifest',
	#package : 'System-Model',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestSystemModel class >> manuallyResolvedDependencies [
	^ #(#'Collections-Abstract')
]
