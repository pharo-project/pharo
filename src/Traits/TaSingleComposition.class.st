"
I am the superclass of all the operations that modifies a single trait.
"
Class {
	#name : 'TaSingleComposition',
	#superclass : 'TaAbstractComposition',
	#instVars : [
		'inner'
	],
	#category : 'Traits-Compositions',
	#package : 'Traits',
	#tag : 'Compositions'
}

{ #category : 'comparing' }
TaSingleComposition >> = another [
	^ (another class = self class) and: [ another inner = inner ]
]

{ #category : 'users' }
TaSingleComposition >> addUser: aClass [
	"I propagate to the inner trait"
	inner addUser: aClass
]

{ #category : 'transforming selectors' }
TaSingleComposition >> aliasSelector: aSelector [
	^ inner aliasSelector: aSelector
]

{ #category : 'querying' }
TaSingleComposition >> allTraits [
	^ inner allTraits
]

{ #category : 'testing' }
TaSingleComposition >> changesSourceCode: aSelector [

	^ inner changesSourceCode: aSelector
]

{ #category : 'accessing' }
TaSingleComposition >> classComposition [
	^ inner classComposition
]

{ #category : 'accessing' }
TaSingleComposition >> compiledMethodAt: aSelector [
	^ inner compiledMethodAt: aSelector
]

{ #category : 'copying' }
TaSingleComposition >> copyReplacingTraits: aDictionary [

	^ self copy
		  inner: (inner copyReplacingTraits: aDictionary);
		  yourself
]

{ #category : 'copying' }
TaSingleComposition >> copyWithoutTrait: aTrait [
	"My inner composition can be a sum of traits, as in (T1 + T2) - { #foo }. So I remove the trait from it and keep my own operation on the traits that are left."

	| newInner |
	newInner := inner copyWithoutTrait: aTrait.
	(self = aTrait or: [ newInner isEmpty ]) ifTrue: [ ^ newInner ].

	^ self copy
		  inner: newInner;
		  yourself
]

{ #category : 'comparing' }
TaSingleComposition >> hash [
	^ inner hash
]

{ #category : 'testing' }
TaSingleComposition >> includesTrait: aTrait [

	^ inner includesTrait: aTrait
]

{ #category : 'transforming selectors' }
TaSingleComposition >> initializeSelectorForMe [
	^ inner initializeSelectorForMe
]

{ #category : 'accessing' }
TaSingleComposition >> inner [
	^ inner
]

{ #category : 'accessing' }
TaSingleComposition >> inner: anObject [
	inner := anObject
]

{ #category : 'testing' }
TaSingleComposition >> isAliasSelector: aSymbol [
	^ inner isAliasSelector: aSymbol
]

{ #category : 'testing' }
TaSingleComposition >> isLocalAliasSelector: aSymbol [
	^ inner isLocalAliasSelector: aSymbol
]

{ #category : 'accessing' }
TaSingleComposition >> methods [
	^ inner methods
]

{ #category : 'accessing' }
TaSingleComposition >> name [
	^ inner name
]

{ #category : 'querying' }
TaSingleComposition >> originSelectorOf: aSelector [

	^ inner originSelectorOf: aSelector
]

{ #category : 'users' }
TaSingleComposition >> removeUser: aClass [
	"I propagate to the inner trait"
	inner removeUser: aClass
]

{ #category : 'querying' }
TaSingleComposition >> reverseAlias: aSelector [

	^ inner reverseAlias: aSelector
]

{ #category : 'accessing' }
TaSingleComposition >> selectors [
	^ inner selectors
]

{ #category : 'accessing' }
TaSingleComposition >> slots [
	^ inner slots.
]

{ #category : 'deprecated' }
TaSingleComposition >> subject [
	"Do not use... do not access directly to the subject. Kept for compatibility
	To deprecate"
	^ inner
]

{ #category : 'querying' }
TaSingleComposition >> traitDefining: selector [
	^ inner traitDefining: selector
]

{ #category : 'querying' }
TaSingleComposition >> traits [
	^ inner traits
]

{ #category : 'deprecated' }
TaSingleComposition >> transformations [
	^ { self }
]

{ #category : 'operations' }
TaSingleComposition >> without: anotherTrait [
	"Returns a single composition without the trait passed as parameter"
	^ (anotherTrait = self or: [ inner = anotherTrait ])
		ifTrue: [ nil ]
		ifFalse: [ self ]
]
