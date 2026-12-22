"
I am the filter that a `CoBinnedResultSet` gives to its fetchers: I accept an entry when one of the bins of the result set accepts it for the begins-with filter I decorate. This way the fetchers produce exactly the entries the bins will keep, without knowing about the bins.

## Examples

```
CoBinsFilter instanceOnAs
```

## Usage

1. `CoBinnedResultSet>>fetcherFilterFor:` creates me with `bins:decoree:` each time the result set changes its filter.
2. The fetchers keep me as their filter (`CoFetcher>>filter:`, `CoFetcher>>narrowFilter:narrowKey:`) and send me `accepts:` for each entry.

I am immutable once created and cheap to replace.

## Design Rationale

- I delegate the completion string, the case sensitivity and the narrowing comparisons (`isMoreNarrowThan:` and the `isLessNarrowThan…:` double dispatch) to the begins-with filter, so fetchers decide when to reset exactly as before.
- I ask the bins `matchesBeyondPrefix`, so that a fetcher knows if the first letter of the token is all it can rely on, without reading the settings of a bin.
"
Class {
	#name : 'CoBinsFilter',
	#superclass : 'CoFilter',
	#instVars : [
		'bins',
		'decoree'
	],
	#category : 'HeuristicCompletion-Model-Core',
	#package : 'HeuristicCompletion-Model',
	#tag : 'Core'
}

{ #category : 'instance creation' }
CoBinsFilter class >> bins: aCollection decoree: aFilter [

	^ self new
		  bins: aCollection;
		  decoree: aFilter;
		  yourself
]

{ #category : 'instances' }
CoBinsFilter class >> instanceOnAs [

	<sampleInstance>
	^ self
		  bins: {
			  CoBeginsWithBin new.
			  CoToleranceBin new.
			  CoSubsequenceBin new }
		  decoree: (CoCaseSensitiveBeginsWithFilter filterString: 'as')
]

{ #category : 'testing' }
CoBinsFilter >> accepts: anEntry [

	^ bins anySatisfy: [ :bin | bin accepts: anEntry for: decoree ]
]

{ #category : 'accessing' }
CoBinsFilter >> bins: aCollection [

	bins := aCollection
]

{ #category : 'accessing' }
CoBinsFilter >> completionString [

	^ decoree completionString
]

{ #category : 'accessing' }
CoBinsFilter >> decoree [

	^ decoree
]

{ #category : 'accessing' }
CoBinsFilter >> decoree: aFilter [

	decoree := aFilter
]

{ #category : 'testing' }
CoBinsFilter >> isCaseSensitive [

	^ decoree isCaseSensitive
]

{ #category : 'testing' }
CoBinsFilter >> isLessNarrowThanCaseInsensitive: anotherFilter [

	^ decoree isLessNarrowThanCaseInsensitive: anotherFilter
]

{ #category : 'testing' }
CoBinsFilter >> isLessNarrowThanCaseSensitive: anotherFilter [

	^ decoree isLessNarrowThanCaseSensitive: anotherFilter
]

{ #category : 'testing' }
CoBinsFilter >> isLessNarrowThanNegation: anotherFilter [

	^ decoree isLessNarrowThanNegation: anotherFilter
]

{ #category : 'testing' }
CoBinsFilter >> isMoreNarrowThan: anotherFilter [

	^ decoree isMoreNarrowThan: anotherFilter
]

{ #category : 'testing' }
CoBinsFilter >> matchesBeyondPrefix [

	^ bins anySatisfy: [ :bin | bin matchesBeyondPrefix ]
]
