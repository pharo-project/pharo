"
I can remove a method from a trait.
I implement the #- operator.
"
Class {
	#name : 'TaRemoveMethod',
	#superclass : 'TaSingleComposition',
	#instVars : [
		'removedSelectors'
	],
	#category : 'Traits-Compositions',
	#package : 'Traits',
	#tag : 'Compositions'
}

{ #category : 'instance creation' }
TaRemoveMethod class >> remove: anArrayOfSelectors to: aTrait [
	^ self new
		removedSelectors: anArrayOfSelectors;
		inner: aTrait;
		yourself
]

{ #category : 'comparing' }
TaRemoveMethod >> = anotherComposition [
	"The removed selectors are part of the composition: a trait without #< is not the trait without #>"

	^ super = anotherComposition and: [ removedSelectors asSet = anotherComposition removedSelectors asSet ]
]

{ #category : 'accessing' }
TaRemoveMethod >> compiledMethodAt: aSelector [
	(removedSelectors includes: aSelector ) ifTrue:[NotFound signalFor: aSelector].
	^ inner compiledMethodAt: aSelector
]

{ #category : 'copying' }
TaRemoveMethod >> copyTraitExpression [
	^ self class remove: removedSelectors to: inner
]

{ #category : 'comparing' }
TaRemoveMethod >> hash [

	^ super hash bitXor: removedSelectors asSet hash
]

{ #category : 'testing' }
TaRemoveMethod >> isTraitExclusion [
	^ true
]

{ #category : 'accessing' }
TaRemoveMethod >> methods [
	^ inner methods reject: [ :e | removedSelectors includes: e selector ]
]

{ #category : 'accessing' }
TaRemoveMethod >> removedSelectors [
	^ removedSelectors
]

{ #category : 'accessing' }
TaRemoveMethod >> removedSelectors: anObject [
	removedSelectors := anObject
]

{ #category : 'accessing' }
TaRemoveMethod >> selectors [
	^ inner selectors reject: [ :selector | removedSelectors includes: selector ]
]

{ #category : 'printing' }
TaRemoveMethod >> traitCompositionExpression [
	^ String
		streamContents: [ :s |
			s
				nextPutAll: self inner traitCompositionExpressionWithParens;
				nextPutAll: ' - '.
			removedSelectors printAsSelfEvaluatingFormOn: s ]
]

{ #category : 'querying' }
TaRemoveMethod >> traitDefining: aSelector [
	(removedSelectors includes: aSelector ) ifTrue:[NotFound signalFor: aSelector].
	^ inner traitDefining: aSelector
]
