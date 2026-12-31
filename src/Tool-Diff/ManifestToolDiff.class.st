"
I show the differences between two texts, with Morphic: side by side with `DiffMorph`, or in one text with `UnifiedDiffChangesMorph`. `MergeDiffMorph` also lets the user choose the side to keep.

*Depends on*: `Text-Diff`, which computes the differences, and `Morphic-Widgets`.

*Used by*: `Spec2-Adapters-Morphic`, which gives my morphs to Spec, `Calypso-SystemPlugins-MethodDiffTool` and `Tool-ExternalBrowser`.
"
Class {
	#name : 'ManifestToolDiff',
	#superclass : 'PackageManifest',
	#category : 'Tool-Diff-Manifest',
	#package : 'Tool-Diff',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestToolDiff class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'System-Localization')
]
