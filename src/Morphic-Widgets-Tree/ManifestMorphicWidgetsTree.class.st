"
I hold `MorphTreeMorph`, a widget for trees and lists with columns. It is older than `Morphic-Widgets-FastTable`, which shows trees too and creates only the visible rows.

`MorphTreeModel` gives the root items, and `MorphTreeNodeModel` wraps each item to answer its text and its children. Both are subclassed for each tree.

*Used by*: `NewTools-ProfilerUI`, `Spec2-Adapters-Morphic` and `Morphic-Deprecated`.
"
Class {
	#name : 'ManifestMorphicWidgetsTree',
	#superclass : 'PackageManifest',
	#category : 'Morphic-Widgets-Tree-Manifest',
	#package : 'Morphic-Widgets-Tree',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestMorphicWidgetsTree class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'System-Localization')
]
