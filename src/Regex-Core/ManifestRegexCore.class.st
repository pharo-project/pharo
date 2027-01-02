"
I am the regular expressions of Pharo, written in Pharo by Vassili Bykov.

## Entry points

I extend `String` with the messages that most code uses, such as `matchesRegex:`, `allRegexMatches:` and `copyWithRegex:matchesReplacedWith:`.
`asRegex` answers a `RxMatcher`, to use the same expression many times.

```smalltalk
'a1b22' allRegexMatches: '[0-9]+'
```

`RxParser` builds a tree of nodes, the `Rxs*` classes, from the expression. `RxMatcher` compiles it into a network of links, the `Rxm*` classes, which does the matching.

## Interactions with other packages

*Used by*: `Calypso-NavigationModel`, `Morphic-Widgets-FastTable` and `Spec2-Core`, to filter lists, and `Refactoring-Transformations`.
"
Class {
	#name : 'ManifestRegexCore',
	#superclass : 'PackageManifest',
	#category : 'Regex-Core-Manifest',
	#package : 'Regex-Core',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestRegexCore class >> manuallyResolvedDependencies [
	^ #(#'Collections-Abstract')
]
