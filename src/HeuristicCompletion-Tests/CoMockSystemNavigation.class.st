"
I am a mock environment. The tests use me to scope the environment to a known one.
"
Class {
	#name : 'CoMockSystemNavigation',
	#superclass : 'Object',
	#instVars : [
		'globals',
		'selectors'
	],
	#category : 'HeuristicCompletion-Tests-Mocks',
	#package : 'HeuristicCompletion-Tests',
	#tag : 'Mocks'
}

{ #category : 'queries' }
CoMockSystemNavigation >> allGlobalNamesDo: aBlock [

	globals do: [ :e | aBlock value: e  ]
]

{ #category : 'queries' }
CoMockSystemNavigation >> allGlobalNamesStartingWith: aString do: aBlock caseSensitive: cs [

	globals do: [ :e |
		(aString isEmpty or: [ e beginsWith: aString caseSensitive: cs ])
			ifTrue: [ aBlock value: e ] ]
]

{ #category : 'accessing' }
CoMockSystemNavigation >> allSelectorsDo: aBlock [

	selectors do: [ :e |
		aBlock value: e ]
]

{ #category : 'accessing' }
CoMockSystemNavigation >> allSelectorsStartingWith: aString do: aBlock [

	selectors do: [ :e |
		( e beginsWith: aString )
			ifTrue: [ aBlock value: e ] ]
]

{ #category : 'accessing' }
CoMockSystemNavigation >> environment [

	^ globals
]

{ #category : 'accessing' }
CoMockSystemNavigation >> globals [
	^ globals
]

{ #category : 'accessing' }
CoMockSystemNavigation >> globals: anObject [
	globals := anObject
]

{ #category : 'accessing' }
CoMockSystemNavigation >> keys [ 
	"because sometimes we have to extract the keys of the global environment so the Mock should expose the same API."
	^ globals
]

{ #category : 'accessing' }
CoMockSystemNavigation >> selectors [

	^ selectors
]

{ #category : 'accessing' }
CoMockSystemNavigation >> selectors: anObject [

	selectors := anObject
]
