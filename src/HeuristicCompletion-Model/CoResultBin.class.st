"
I represent one kind of match of the completion token inside a `CoBinnedResultSet`, such as the entries beginning with the token, the approximate matches or the abbreviations.

My subclasses define what matches: `accepts: anEntry for: aFilter` answers whether an entry belongs to me for the token and case sensitivity of a begins-with filter. I keep the entries added to me (`add:for:`, `results`) until the result set changes its filter and empties me (`discardResults`). A subclass may keep its entries in its own order.

## Examples

```
CoBeginsWithBin instanceOnMistypedDegree.
CoToleranceBin instanceOnMistypedDegree.
CoSubsequenceBin instanceOnMistypedDegree
```

## Design Rationale

- I hold no token: the filter is passed with each request, so the same bin can judge entries for the token being typed while the fetchers are being narrowed.
- My settings are mine: a bin copies the defaults of its class when it is created. Two result sets can then match differently, for example the one of the code editor and the one of a search tool.
- I say whether I can accept a name that does not begin with the token (`matchesBeyondPrefix`), so that a fetcher knows, through its filter, how far it can narrow its search.

## Usage

1. `CoBinnedResultSet>>initialize` creates its bins, in the order they should appear in the results.
2. `CoBinsFilter>>accepts:` asks the bins whether a fetcher should produce an entry; `CoBinnedResultSet>>addToBin:` adds each fetched entry to the first bin accepting it.
3. `CoBinnedResultSet>>results` concatenates the `results` of its bins; `CoBinnedResultSet>>replaceFilterWith:` empties them with `discardResults`.

I am mutable and belong to a single result set.
"
Class {
	#name : 'CoResultBin',
	#superclass : 'Object',
	#instVars : [
		'results',
		'scores'
	],
	#category : 'HeuristicCompletion-Model-Core',
	#package : 'HeuristicCompletion-Model',
	#tag : 'Core'
}

{ #category : 'private - demo' }
CoResultBin class >> addDemoEntriesTo: aBin [
	"Add to aBin the demo entries it accepts for the demo token of CoBinnedResultSet."

	| filter |
	filter := CoBinnedResultSet demoFilter.
	CoBinnedResultSet demoEntries select: [ :each | aBin accepts: each for: filter ] thenDo: [ :each | aBin add: each for: filter ]
]

{ #category : 'testing' }
CoResultBin >> accepts: anEntry for: aFilter [
	"Answer whether anEntry belongs to me for the completion token and case sensitivity of aFilter."

	^ self subclassResponsibility
]

{ #category : 'adding' }
CoResultBin >> add: anEntry for: aFilter [

	results add: anEntry
]

{ #category : 'initialization' }
CoResultBin >> discardResults [

	results removeAll.
	scores removeAll
]

{ #category : 'initialization' }
CoResultBin >> initialize [

	super initialize.
	results := OrderedCollection new.
	scores := IdentityDictionary new
]

{ #category : 'adding' }
CoResultBin >> insert: anEntry score: aScore before: aBlock [
	"Add anEntry to my results at its place in their order, aBlock answering whether a score comes before another one; equal scores are ordered by contents.
	The score of each result is kept, so adding an entry computes one score instead of sorting all the results again, which compared scores recomputed for every pair."

	| index |
	scores at: anEntry put: aScore.
	index := results findFirst: [ :each |
		         | other |
		         other := scores at: each.
		         (aBlock value: aScore value: other) or: [ aScore = other and: [ anEntry contents < each contents ] ] ].
	index = 0
		ifTrue: [ results addLast: anEntry ]
		ifFalse: [ results add: anEntry beforeIndex: index ]
]

{ #category : 'testing' }
CoResultBin >> matchesBeyondPrefix [
	"Answer whether I can accept a name that does not begin with the token. Only its first letter is then sure. The answer does not depend on the size of the token: the fetchers are narrowed while it grows."

	^ false
]

{ #category : 'accessing' }
CoResultBin >> results [
	^ results
]
