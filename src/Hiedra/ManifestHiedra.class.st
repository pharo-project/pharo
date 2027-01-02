"
I draw the graph of a history, such as the commits of a repository and their branches, next to the rows of a list.

## Entry points

- `HiRulerBuilder` builds the graph from values and a block that answers the values linked to each one.
- `HiColumnController` gives the picture of each row, to show in a column of a table.

```smalltalk
HiRulerBuilder newRulerValues: { #c. #b. #a } linksBlock: [ :value | value = #a ifTrue: [ #( ) ] ifFalse: [ #( a ) ] ]
```

`Hiedra-Examples` shows how to use me in Morphic and in Spec.

## Interactions with other packages

*Depends on*: `Athens-Cairo`, to draw.

*Used by*: `Iceberg-TipUI`, for the history of a repository, and `NewTools-Epicea`, for the log of changes.
"
Class {
	#name : 'ManifestHiedra',
	#superclass : 'PackageManifest',
	#category : 'Hiedra-Manifest',
	#package : 'Hiedra',
	#tag : 'Manifest'
}
