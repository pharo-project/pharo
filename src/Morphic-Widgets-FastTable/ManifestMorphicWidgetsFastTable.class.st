"
I hold FastTable, the table and tree widget of Morphic. It creates only the rows that are visible, so it shows large collections quickly.
The lists, tables and trees of Spec2 use me.

## Entry points

- `FTTableMorph` is the widget: a list, or a table with columns.
- `FTDataSource` gives the content of the rows. `FTSimpleDataSource` shows a collection, and `FTTreeDataSource` a tree.
- `FTEasyListMorph` is a list easier to set up, with blocks.

```smalltalk
FTTableMorph new
	extent: 200 @ 400;
	dataSource: (FTSimpleDataSource elements: (1 to: 10000));
	openInWindow
```

## Interactions with other packages

*Depends on*: `Morphic-Core` and `Morphic-Widgets`, and `Regex-Core` for the filter.

*Used by*: `Spec2-Adapters-Morphic`, `Spec2-Adapters-Morphic-ListView`, `Calypso-Browser` and `Microdown-RichTextComposer`.

## Extension points

- `FTDataSource` is subclassed to show another content. Do this and do not subclass `FTTableMorph`.
- `FTFunction` is subclassed to add an action on the content, such as the search and the filter.
- `FTSelectionStrategy` and `FTSelectionModeStrategy` are subclassed to select in another way.
"
Class {
	#name : 'ManifestMorphicWidgetsFastTable',
	#superclass : 'PackageManifest',
	#category : 'Morphic-Widgets-FastTable-Manifest',
	#package : 'Morphic-Widgets-FastTable',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestMorphicWidgetsFastTable class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Transcript-NonInteractive')
]
