"
I check that a Calypso browser opens the result of a query in the image's method browser (`Smalltalk tools messageList`).
"
Class {
	#name : 'ClySpawnQueryBrowserTest',
	#superclass : 'TestCase',
	#instVars : [
		'methodBrowser'
	],
	#category : 'Calypso-SystemTools-QueryBrowser-Tests-Tests',
	#package : 'Calypso-SystemTools-QueryBrowser-Tests',
	#tag : 'Tests'
}

{ #category : 'helpers' }
ClySpawnQueryBrowserTest >> methodOnlyImplementedByClySpawnQueryBrowserTest [
	"The implementors query of my tests finds this method, and only it"

	
]

{ #category : 'helpers' }
ClySpawnQueryBrowserTest >> spawnImplementorsQuery [

	| calypso |
	calypso := ClyFullBrowserMorph onDefaultEnvironment.
	methodBrowser := calypso spawnQueryBrowserOn: 
			(ClyMessageImplementorsQuery of: #methodOnlyImplementedByClySpawnQueryBrowserTest)
]

{ #category : 'running' }
ClySpawnQueryBrowserTest >> tearDown [

	methodBrowser ifNotNil: [ methodBrowser withWindowDo: #close ].
	super tearDown
]

{ #category : 'tests' }
ClySpawnQueryBrowserTest >> testSpawnQueryBrowserShowsQueryResultInMethodBrowser [

	self spawnImplementorsQuery.

	self assert: methodBrowser methods asArray equals: { (self class >> #methodOnlyImplementedByClySpawnQueryBrowserTest) }
]

{ #category : 'tests' }
ClySpawnQueryBrowserTest >> testSpawnedMethodBrowserIgnoresChangedMethodsOutsideQuery [

	self spawnImplementorsQuery.

	self deny: (methodBrowser acceptsItem: Object >> #printString fromAnnouncement: nil)
]

{ #category : 'tests' }
ClySpawnQueryBrowserTest >> testSpawnedMethodBrowserKeepsChangedMethodsOfQuery [

	self spawnImplementorsQuery.

	self assert:
		(methodBrowser acceptsItem: self class >> #methodOnlyImplementedByClySpawnQueryBrowserTest fromAnnouncement: nil)
]

{ #category : 'tests' }
ClySpawnQueryBrowserTest >> testSpawnedMethodBrowserShowsAddedMethodOfQuery [

	| addedMethod |
	self spawnImplementorsQuery.
	"Compiled but not installed: the browser only needs the announcement"
	addedMethod := Object compiler compile: 'methodOnlyImplementedByClySpawnQueryBrowserTest'.

	methodBrowser handleMethodAdded: (MethodAdded method: addedMethod).

	self assert: (methodBrowser methods includes: addedMethod)
]
