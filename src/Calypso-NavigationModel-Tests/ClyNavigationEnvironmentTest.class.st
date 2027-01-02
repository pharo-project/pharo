Class {
	#name : 'ClyNavigationEnvironmentTest',
	#superclass : 'ClyAbstractNavigationEnvironmentTest',
	#category : 'Calypso-NavigationModel-Tests',
	#package : 'Calypso-NavigationModel-Tests'
}

{ #category : 'helpers' }
ClyNavigationEnvironmentTest >> createQueryFromScope: aScope [
	aScope bindTo: environment.
	^ ClyReturningScopeBasisExampleQuery from: aScope
]

{ #category : 'helpers' }
ClyNavigationEnvironmentTest >> createQueryFromScopeOf: aBasisObject [
	^ self createQueryFromScope: (ClyExampleScope of: aBasisObject)
]

{ #category : 'tests' }
ClyNavigationEnvironmentTest >> testCheckEmptyQueryWhenThereIsEmptyResult [

	| query result |
	query := self createQueryFromScope: ClyExampleScope empty.
	result := environment query: query.
	self assert: result items isEmpty.

	self assert: (environment isQueryEmpty: query)
]

{ #category : 'tests' }
ClyNavigationEnvironmentTest >> testCheckEmptyQueryWhenThereIsNoResultButItWouldBeEmpty [

	| query |
	query := self createQueryFromScope: ClyExampleScope empty.

	self assert: (environment isQueryEmpty: query)
]

{ #category : 'tests' }
ClyNavigationEnvironmentTest >> testCheckEmptyQueryWhenThereIsNoResultButItWouldNotBeEmpty [

	| query |
	query := self createQueryFromScopeOf: self class.

	self deny: (environment isQueryEmpty: query)
]

{ #category : 'tests' }
ClyNavigationEnvironmentTest >> testCheckEmptyQueryWhenThereIsNotEmptyResult [

	| query result |
	query := self createQueryFromScopeOf: self class.
	result := environment query: query.
	self assert: result items isNotEmpty.

	self deny: (environment isQueryEmpty: query)
]

{ #category : 'tests' }
ClyNavigationEnvironmentTest >> testClyCleanGarbagePreservesMultipleCollisionClusters [
	| cache liveA liveB keyDead1 keyLiveA keyDead2 keyLiveB |
	cache := WeakValueDictionary new: 11.
	keyDead1 := 1.
	keyLiveA := 1 + cache capacity.
	keyDead2 := 5.
	keyLiveB := 5 + cache capacity.
	liveA := Object new.
	liveB := Object new.

	cache at: keyDead1 put: Object new.
	cache at: keyLiveA put: liveA.
	cache at: keyDead2 put: Object new.
	cache at: keyLiveB put: liveB.
	SmalltalkImage current garbageCollect.

	self assert: (cache clyIncludesCleanedKey: keyDead1).
	self assert: (cache clyIncludesCleanedKey: keyDead2).
	self deny: (cache clyIncludesCleanedKey: keyLiveA).
	self deny: (cache clyIncludesCleanedKey: 999999).

	cache clyCleanGarbage.

	self deny: (cache clyIncludesCleanedKey: keyDead1).
	self deny: (cache clyIncludesCleanedKey: keyDead2).
	self assert: (cache at: keyLiveA) identicalTo: liveA.
	self assert: (cache at: keyLiveB) identicalTo: liveB.
	self assert: cache isHealthy
]

{ #category : 'tests' }
ClyNavigationEnvironmentTest >> testConcurrentQueriesShareCachedResultSafely [
	| done results |
	done := Semaphore new.
	results := SharedQueue new.
	4 timesRepeat: [
		[ 1 to: 20 do: [ :i |
			results nextPut: (environment query: (self createQueryFromScopeOf: self class)) ].
		  done signal ] fork ].
	4 timesRepeat: [ done wait ].
	self assert: results size equals: 80.
	self assert: environment queryCache isHealthy
]

{ #category : 'tests' }
ClyNavigationEnvironmentTest >> testMakeQueryOfResultAsReadOnlyObjectWhenItIsExecuted [

	| query |
	query := self createQueryFromScopeOf: self class.
	environment query: query.

	self assert: query isReadOnlyObject
]

{ #category : 'tests' }
ClyNavigationEnvironmentTest >> testMakeQueryScopeOfResultAsReadOnlyObjectWhenItIsExecuted [

	| query |
	query := self createQueryFromScopeOf: self class.
	environment query: query.

	self assert: query scope isReadOnlyObject
]

{ #category : 'tests' }
ClyNavigationEnvironmentTest >> testProcessingQueryCacheWhenSomeWasCollectedAsGarbage [

	| evaluated |
	environment query: (self createQueryFromScopeOf: self class).
	Smalltalk garbageCollectMost; garbageCollectMost.

	evaluated := false.
	environment withCachedQueriesDo: [ :each | evaluated := true ].

	self deny: evaluated
]

{ #category : 'tests' }
ClyNavigationEnvironmentTest >> testQueryCacheShouldBeWeak [

	| cache query |
	query := self createQueryFromScopeOf: self class.
	environment query: query.
	Smalltalk garbageCollectMost; garbageCollectMost.

	cache := environment cachedResultOf: query.
	self assert: cache equals: nil
]

{ #category : 'tests' }
ClyNavigationEnvironmentTest >> testQueryExecutionShouldRemoveOldWeaklyGarbagedCache [

	| result query |
	query := self createQueryFromScopeOf: self class.
	environment query: query.
	Smalltalk garbageCollectMost; garbageCollectMost.
	result := environment cachedResultOf: query.
	self assert: result equals: nil.

	result := environment query: (self createQueryFromScopeOf: self class superclass).
	self deny: (environment queryCache includesKey: query)
]

{ #category : 'tests' }
ClyNavigationEnvironmentTest >> testQueryExecutionWhenResultWasWeaklyCollectedAsGarbage [
	| cache result result2 query |
	query := self createQueryFromScopeOf: self class.
	environment query: query.
	Smalltalk
		garbageCollectMost;
		garbageCollectMost.
	cache := environment cachedResultOf: query.
	self assert: cache equals: nil.

	result := environment query: query.
	self assert: result class equals: ClyRawQueryResult.
	result2 := environment query: query.
	self assert: result identicalTo: result2
]

{ #category : 'tests' }
ClyNavigationEnvironmentTest >> testQueryResultShouldBeCached [
	| result1 result2 |
	result1 := environment query: (self createQueryFromScopeOf: self class).
	result2 := environment query: (self createQueryFromScopeOf: self class).

	self assert: result1 identicalTo: result2
]
