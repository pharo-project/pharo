"
I compute the differences between two texts, line by line, and show them as one text with the added and the removed lines in color.

`TextDiffBuilder` does the work, `ClassDiffBuilder` compares word by word, and `PrettyTextDiffBuilder` formats the source code before it compares.

```smalltalk
TextDiffBuilder buildDisplayPatchFrom: 'one
two' to: 'one
three'
```

## Interactions with other packages

*Depends on*: `Text-Core`, for the result.

*Used by*: `Tool-Diff`, which shows two texts side by side, `Morphic-Widgets`, `NewTools-MethodBrowsers` and `NewTools-CodeCritiques`.
"
Class {
	#name : 'ManifestTextDiff',
	#superclass : 'PackageManifest',
	#category : 'Text-Diff-Manifest',
	#package : 'Text-Diff',
	#tag : 'Manifest'
}
