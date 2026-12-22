Class {
	#name : 'CoBinnedResultSetTest',
	#superclass : 'CoBasicCompletionTest',
	#instVars : [
		'completion'
	],
	#category : 'HeuristicCompletion-Tests-Core',
	#package : 'HeuristicCompletion-Tests',
	#tag : 'Core'
}

{ #category : 'running' }
CoBinnedResultSetTest >> setUp [

	super setUp.
	self completionClass addInstanceVariable: 'ba'.
	completion := CoBinnedResultSet fetcher: (CoInstanceVariableFetcher new
		               completionClass: self completionClass;
		               yourself)
]

{ #category : 'tests' }
CoBinnedResultSetTest >> testBroadenFilterAfterFetchCompletionShouldBroadenResults [

	completion replaceFilterWith: (CoCaseSensitiveBeginsWithFilter filterString: 'ba').
	completion fetch: 1.
	completion replaceFilterWith: (CoCaseSensitiveBeginsWithFilter filterString: 'b').

	self assertEntry: completion first equals: (CoInstVarEntry contents: 'b' node: nil)
]

{ #category : 'tests' }
CoBinnedResultSetTest >> testBroadenFilterAfterFetchCompletionShouldBroadenResultsWhenCaseInsensitve [

	completion replaceFilterWith: (CoCaseInsensitiveBeginsWithFilter filterString: 'BA').
	completion fetch: 1.
	completion replaceFilterWith: (CoCaseInsensitiveBeginsWithFilter filterString: 'B').

	self
		assertEntry: completion first
		equals: (CoInstVarEntry contents: 'b' node: nil)
]

{ #category : 'tests' }
CoBinnedResultSetTest >> testBroaderFilterCompletionShouldBroadenResults [

	completion replaceFilterWith: (CoCaseSensitiveBeginsWithFilter filterString: 'ba').
	completion replaceFilterWith: (CoCaseSensitiveBeginsWithFilter filterString: 'b').

	self assertEntry: completion first equals: (CoInstVarEntry contents: 'b' node: nil)
]

{ #category : 'tests' }
CoBinnedResultSetTest >> testBroaderFilterCompletionShouldBroadenResultsWhenCaseInsensitive [

	completion replaceFilterWith: (CoCaseInsensitiveBeginsWithFilter filterString: 'ba').
	completion replaceFilterWith: (CoCaseInsensitiveBeginsWithFilter filterString: 'B').

	self assertEntry: completion first equals: (CoInstVarEntry contents: 'b' node: nil)
]

{ #category : 'tests' }
CoBinnedResultSetTest >> testCompletionWithElementsToFetchShouldHaveMore [

	self assert: completion hasMoreElements
]

{ #category : 'tests' }
CoBinnedResultSetTest >> testCompletionWithNoElementsToFetchShouldNotHaveMore [

	| c |
	c := CoBinnedResultSet fetcher: (CoInstanceVariableFetcher new completionClass: self completionClass).
	c fetchAll.
	self deny: c hasMoreElements
]

{ #category : 'tests' }
CoBinnedResultSetTest >> testEnumerateShouldFetch [

	self assertEntry: completion first equals: (CoInstVarEntry contents: 'a' node: nil)
]

{ #category : 'tests' }
CoBinnedResultSetTest >> testFilterCompletionAfterFetchingShouldNarrowResults [

	completion fetch: 1.
	completion replaceFilterWith: (CoCaseSensitiveBeginsWithFilter filterString: 'b').

	self assertEntry: completion first equals: (CoInstVarEntry contents: 'b' node: nil)
]

{ #category : 'tests' }
CoBinnedResultSetTest >> testFilterTwiceWithSameCompletionShouldReturnSameResults [

	completion replaceFilterWith: (CoCaseSensitiveBeginsWithFilter filterString: 'ba').
	completion fetch: 2.
	completion replaceFilterWith: (CoCaseSensitiveBeginsWithFilter filterString: 'ba').

	self assertCollectionOfEntry: (completion first: 2) equals: { CoInstVarEntry contents: 'ba' node: nil }
]

{ #category : 'tests' }
CoBinnedResultSetTest >> testNarrowFilterAfterFetchCompletionShouldNarrowResults [

	completion replaceFilterWith: (CoCaseSensitiveBeginsWithFilter filterString: 'b').
	completion fetch: 1.
	completion replaceFilterWith: (CoCaseSensitiveBeginsWithFilter filterString: 'ba').

	self assertEntry: completion first equals: (CoInstVarEntry contents: 'ba' node: nil)
]

{ #category : 'tests' }
CoBinnedResultSetTest >> testNarrowerFilterCompletionShouldNarrowResults [

	completion replaceFilterWith: (CoCaseSensitiveBeginsWithFilter filterString: 'b').
	completion replaceFilterWith: (CoCaseSensitiveBeginsWithFilter filterString: 'ba').

	self assertEntry: completion first equals: (CoInstVarEntry contents: 'ba' node: nil)
]

{ #category : 'tests' }
CoBinnedResultSetTest >> testReplacingTheLastCharacterKeepsTheEntriesOfTheNewToken [
	"abc then abd has the same size, so the result set narrows its fetcher although abd does not extend abc. The entries of abd must still be found: the history fetcher scans its source again after its narrowed cache. The fetcher is built as CoASTResultSetBuilder>>configureFetcherForNode:usingHeuristicAvoidingRepetitions: builds it."

	| toleranceWasEnabled |
	self completionClass
		addInstanceVariable: 'abc';
		addInstanceVariable: 'abd'.
	completion := CoBinnedResultSet fetcher: (CoInstanceVariableFetcher new
		               completionClass: self completionClass;
		               yourself) withoutRepetition withNarrowHistory.
	toleranceWasEnabled := CoToleranceBin enabled.
	CoToleranceBin disable.
	[
		completion replaceFilterWith: (CoCaseSensitiveBeginsWithFilter filterString: 'abc').
		completion fetchAll.
		completion replaceFilterWith: (CoCaseSensitiveBeginsWithFilter filterString: 'abd').

		self assertCollectionOfEntry: completion fetchAll results equals: { (CoInstVarEntry contents: 'abd' node: nil) } ] ensure: [
		toleranceWasEnabled ifTrue: [ CoToleranceBin enable ] ]
]

{ #category : 'tests' }
CoBinnedResultSetTest >> testResetFilterShouldRetrievePreviousResults [

	completion replaceFilterWith: (CoCaseSensitiveBeginsWithFilter filterString: 'b').
	completion fetch: 5.
	completion resetFilter.

	self assertEntry: completion first equals: (CoInstVarEntry contents: 'a' node: nil)
]

{ #category : 'tests' }
CoBinnedResultSetTest >> testResetFilterWithNoFilterSetShouldNotAlterResults [

	completion resetFilter.

	self assertEntry: completion first equals: (CoInstVarEntry contents: 'a' node: nil)
]
