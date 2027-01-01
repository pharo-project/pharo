"
I hold widgets of Morphic that Pharo does not use anymore, with their examples: tabs, expanders, paginated trees, multi-column lists and dialogs. Pharo loads me so that the projects that still use them work.
Do not use me in new code. Write the user interfaces with Spec2, and the tables and trees of Morphic with `Morphic-Widgets-FastTable`.

*Depends on*: `Morphic-Core`, `Morphic-Widgets` and `Morphic-Widgets-Tree`. No other package must depend on me.
"
Class {
	#name : 'ManifestMorphicDeprecated',
	#superclass : 'PackageManifest',
	#category : 'Morphic-Deprecated-Manifest',
	#package : 'Morphic-Deprecated',
	#tag : 'Manifest'
}

{ #category : 'deprecation' }
ManifestMorphicDeprecated class >> isDeprecated [

	^ true
]

{ #category : 'meta-data - dependency analyser' }
ManifestMorphicDeprecated class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #()
]
