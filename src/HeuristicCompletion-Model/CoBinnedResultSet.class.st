"
I am the result set of the completion: I group the entries of a fetcher in bins, so that the entries beginning with the completion token come first, then the approximate matches (typos), then the entries containing the characters of the token in order (abbreviations, such as `dgr` for `degree`).

I am built on a (possibly composed) fetcher and a begins-with filter, which carries the completion token and the case sensitivity. My bins (`CoBeginsWithBin`, `CoToleranceBin`, `CoSubsequenceBin`) decide which entries match; I put each entry in the first bin accepting it, and `results` answers the bins concatenated. My API: `first:`, `isNotEmpty`, `replaceFilterWith:`, `resetFilter`, `fetchAll`.

## Examples

```
CoBinnedResultSet exampleOnMistypedDegree
```

## Design Rationale

- The bins are the only place where matching is defined. The fetchers do not know about them: they receive a `CoBinsFilter` that accepts an entry when one of my bins does, so they keep filtering lazily, close to the source, and the narrow-history fetcher keeps working.
- This replaces the former `CoToleranceFilter`, which decorated the begins-with filter and reordered the results after the fact; a new kind of match is now a new bin, not a new filter decorator.
- The bins receive the begins-with filter rather than reading the token from me: the fetcher filter is replaced before I change my own filter, and the bins must judge entries for the new token.

## Usage

1. `CoASTResultSetBuilder>>configureFetcher:forNode:` creates me with `fetcher:` and sets my filter.
2. `CoCompletionContext` keeps me as its completion: it asks me for `first: 20` entries to fill the menu (`CoCompletionContext>>entries`) and whether I have entries (`isNotEmpty`).
3. When the user types or deletes characters, `CoCompletionContext>>narrowWith:` sends me `replaceFilterWith:`: I narrow or broaden my fetcher and empty my bins, which refill on the next request.

I am mutable and live as long as one completion session; I am not meant to be shared between processes.

## Implementation Notes

- I fetch lazily: `fetch:` pulls entries until enough of them landed in a bin, so an exact match found late can come after approximate matches found earlier only if more entries are requested.
- Narrowing reuses what was fetched for the shorter token. This is exact for the begins-with and subsequence bins, whose matches only shrink when the token grows; the tolerance bin allows more edits for longer tokens, so it may miss a few entries until the token is broadened again.
"
Class {
	#name : 'CoBinnedResultSet',
	#superclass : 'Object',
	#instVars : [
		'fetcher',
		'filter',
		'bins'
	],
	#classVars : [
		'SorterClass'
	],
	#category : 'HeuristicCompletion-Model-Core',
	#package : 'HeuristicCompletion-Model',
	#tag : 'Core'
}

{ #category : 'accessing' }
CoBinnedResultSet class >> approximateMatchesLimit [
	"Answer how many approximate matches (tolerance and subsequence bins) a fetch may collect before it stops, even if it has not found enough exact matches.
	200 bounds the cost of a scan when the token has few exact matches (a typo or an abbreviation reads every name otherwise), while being too large for the noise of the early fetchers to fill, unlike the 20 entries of a menu page."

	^ 200
]

{ #category : 'private - demo' }
CoBinnedResultSet class >> demoEntries [

	^ #( 'degree' 'size' 'degreesToRadians' 'dgreeLabel' 'drgee' 'digger' 'diagreement' ) collect: [ :each |
		  CoEntry contents: each node: nil ]
]

{ #category : 'private - demo' }
CoBinnedResultSet class >> demoFilter [

	^ CoCaseSensitiveBeginsWithFilter filterString: 'dgree'
]

{ #category : 'examples' }
CoBinnedResultSet class >> exampleOnMistypedDegree [
	"The entries found for the token dgree, bin by bin: those beginning with it, the close ones from the closest, and those containing its characters in order."

	<example>
	| resultSet |
	resultSet := self instanceOnMistypedDegree.
	resultSet fetchAll.
	^ (resultSet bins collect: [ :bin | bin class name -> (bin results collect: [ :each | each contents ] as: Array) ] as: Array)
		  inspect
]

{ #category : 'instance creation' }
CoBinnedResultSet class >> fetcher: aFetcher [

	^ self new
		fetcher: aFetcher;
		yourself
]

{ #category : 'instances' }
CoBinnedResultSet class >> instanceOnMistypedDegree [

	<sampleInstance>
	^ (self fetcher: (CoCollectionFetcher onCollection: self demoEntries))
		  filter: self demoFilter;
		  yourself
]

{ #category : 'instance creation' }
CoBinnedResultSet class >> onContext: aCompletionContext fetcher: aFetcher [

	^ self new
		fetcher: aFetcher;
		yourself
]

{ #category : 'instance creation' }
CoBinnedResultSet class >> sorterClass [


	^ SorterClass
]

{ #category : 'instance creation' }
CoBinnedResultSet class >> sorterClass: aClass [
	"not sure that we will keep it. 
	For now we do not use it."
	SorterClass := aClass
]

{ #category : 'initialization' }
CoBinnedResultSet >> addDefaultBins [
	
	bins 
		add: CoBeginsWithBin new;
		add: CoSubsequenceBin new;
		add: CoToleranceBin new
]

{ #category : 'fetching' }
CoBinnedResultSet >> addToBin: anEntry [
	"Put anEntry in the first bin accepting it. Answer whether a bin took it."

	bins detect: [ :bin | bin accepts: anEntry for: filter ] ifFound: [ :bin |
		bin add: anEntry for: filter.
		^ true ].
	^ false
]

{ #category : 'accessing' }
CoBinnedResultSet >> approximateMatchesCount [
	"Answer how many entries the bins after the begins-with one hold."

	^ bins allButFirst inject: 0 into: [ :sum :bin | sum + bin results size ]
]

{ #category : 'accessing' }
CoBinnedResultSet >> bins [

	^ bins
]

{ #category : 'accessing' }
CoBinnedResultSet >> bins: aCollection [

	bins := aCollection
]

{ #category : 'accessing' }
CoBinnedResultSet >> completionToken [

	^ filter completionString
]

{ #category : 'private' }
CoBinnedResultSet >> discardResults [

	bins do: [ :bin | bin discardResults ]
]

{ #category : 'enumerating' }
CoBinnedResultSet >> ensureResults: aSize [

	self results size >= aSize ifTrue: [ ^ self ].
	self fetch: aSize - self results size
]

{ #category : 'fetching' }
CoBinnedResultSet >> fetch: requiredNumber [
	"Pull entries from the fetcher until requiredNumber of them landed in the first (begins-with) bin, the other bins hold self class approximateMatchesLimit entries, or the fetcher is exhausted.
	Only exact matches count: approximate matches found early (BlAnimation for BlL) must not end the scan before the exact ones (BlLinearLayout) are reached."

	| exactBin exactTarget |
	exactBin := bins first.
	exactTarget := exactBin results size + requiredNumber.
	[
		exactBin results size < exactTarget and: [
			self approximateMatchesCount < self class approximateMatchesLimit and: [ fetcher atEnd not ] ] ] whileTrue: [
		fetcher next ifNotNil: [ :newResult | self addToBin: newResult ] ]
]

{ #category : 'fetching' }
CoBinnedResultSet >> fetchAll [

	fetcher upToEnd do: [ :each | self addToBin: each ]
]

{ #category : 'accessing' }
CoBinnedResultSet >> fetcher [
	^ fetcher
]

{ #category : 'accessing' }
CoBinnedResultSet >> fetcher: anObject [

	fetcher := anObject
]

{ #category : 'private' }
CoBinnedResultSet >> fetcherFilterFor: aFilter [
	"The fetchers produce every entry one of my bins accepts for aFilter."

	^ CoBinsFilter bins: bins decoree: aFilter
]

{ #category : 'accessing' }
CoBinnedResultSet >> filter [

	^ filter
]

{ #category : 'accessing' }
CoBinnedResultSet >> filter: aFilter [

	filter := aFilter.
	fetcher filter: (self fetcherFilterFor: filter)
]

{ #category : 'enumerating' }
CoBinnedResultSet >> first [

	self ensureResults: 1.
	^ self results first
]

{ #category : 'accessing' }
CoBinnedResultSet >> first: anInteger [

	self ensureResults: anInteger.

	self results size > anInteger
		ifTrue: [ ^ self results first: anInteger ].
	^ self results
]

{ #category : 'testing' }
CoBinnedResultSet >> hasMoreElements [

	^ fetcher atEnd not
]

{ #category : 'initialization' }
CoBinnedResultSet >> initialize [
	"The bins in priority order: names beginning with the token, then abbreviations (scored subsequences), then typos (edit distance)."

	super initialize.
	filter := CoFilter empty.
	bins := OrderedCollection new.
	self addDefaultBins
]

{ #category : 'testing' }
CoBinnedResultSet >> isNotEmpty [

	^ self results isNotEmpty or: [ fetcher atEnd not ]
]

{ #category : 'api-filtering' }
CoBinnedResultSet >> replaceFilterWith: newFilter [

	"The fetcher's cache can be narrowed. It holds the raw entries pulled from the system (selectors, globals…) for the
  current token. When the token grows from dgr to dgre, every candidate for dgre was already a candidate for dgr. So
  narrowFilter:narrowKey: keeps what was fetched, re-filters it, and goes on from there instead of rescanning the image.
  CoNarrowHistoryFetcher also stores each step in its history, so deleting a character (unnarrowFilter:narrowKey:)
  restores the earlier list instead of refetching it. This is the expensive part, and it's what narrowing saves.

  The bins hold a judgement on each entry, and that judgement depends on the token. Which bin an entry is in, and its
  score, are computed for one token, and they change when the token changes:
  - An entry can move to another bin. degree is a typo or abbreviation of dgr, but for de it's a begins-with match.
    OrderedCollection landed in the tolerance bin for OC, and it may land elsewhere for Ord.
  - Scores change. CoSubsequenceBin keeps its entries sorted by score, and every score is recomputed for the new token.
  - An entry can stop being accepted.

  So the bins can't simply be filtered like the fetcher. discardResults empties them, and the next first: refills them
  through fetch: -> addToBin:. That refill pulls from the already narrowed fetcher, so it only re-classifies entries
  already in memory and doesn't scan the system again."


	| fetcherFilter |
	newFilter completionString = filter completionString ifTrue: [ ^ self ].
	fetcherFilter := self fetcherFilterFor: newFilter.
	fetcher := newFilter completionString size >= filter completionString size
		           ifTrue: [ fetcher narrowFilter: fetcherFilter narrowKey: newFilter completionString ]
		           ifFalse: [ fetcher unnarrowFilter: fetcherFilter narrowKey: newFilter completionString ].
	self discardResults.
	filter := newFilter
]

{ #category : 'api-filtering' }
CoBinnedResultSet >> resetFilter [

	self discardResults.
	fetcher reset.
	self filter: CoFilter empty
]

{ #category : 'accessing' }
CoBinnedResultSet >> results [

	^ bins flatCollect: [ :bin | bin results ]
]
