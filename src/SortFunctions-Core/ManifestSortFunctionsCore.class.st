"
I hold objects that say how to sort a collection. They replace the sort blocks with two arguments, and can be combined.

```smalltalk
#('abc' 'de' 'fghi') sorted: #size descending
```

## Entry points

- `ascending` and `descending`, sent to a symbol or a block, sort by the value that it answers.
- `,` adds a second function, used when the first one finds two elements equal.
- `undefinedFirst` and `undefinedLast` choose the place of `nil`.

## Interactions with other packages

*Used by*: `Calypso-NavigationModel` and `Calypso-SystemQueries` for the order of their results, `Morphic-Widgets-FastTable` and `DrTests`.

## Extension points

- `SortFunction` is subclassed to define another order, in `collate:with:`.
- `threeWayCompareTo:` is the default comparison. A class implements it to be sorted without a function.
"
Class {
	#name : 'ManifestSortFunctionsCore',
	#superclass : 'PackageManifest',
	#category : 'SortFunctions-Core-Manifest',
	#package : 'SortFunctions-Core',
	#tag : 'Manifest'
}
