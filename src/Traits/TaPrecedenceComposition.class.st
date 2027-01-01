Class {
	#name : 'TaPrecedenceComposition',
	#superclass : 'TaSequence',
	#instVars : [
		'preferedTrait'
	],
	#category : 'Traits-Compositions',
	#package : 'Traits',
	#tag : 'Compositions'
}

{ #category : 'comparing' }
TaPrecedenceComposition >> = anotherComposition [
	"The preferred trait is part of the composition"

	^ super = anotherComposition and: [ preferedTrait = anotherComposition preferedTrait ]
]

{ #category : 'accessing' }
TaPrecedenceComposition >> classComposition [
	^ (self class withAll: (members collect: [:each | each classComposition]))
		preferedTrait: preferedTrait classComposition;
		yourself
]

{ #category : 'copying' }
TaPrecedenceComposition >> copyReplacingTraits: aDictionary [

	^ (super copyReplacingTraits: aDictionary)
		  preferedTrait: (preferedTrait copyReplacingTraits: aDictionary);
		  yourself
]

{ #category : 'copying' }
TaPrecedenceComposition >> copyTraitExpression [

	^ (self class withAll: (members collect: [:each | each copyTraitExpression]))
		preferedTrait: preferedTrait copyTraitExpression;
		yourself
]

{ #category : 'copying' }
TaPrecedenceComposition >> copyWithoutTrait: aTrait [
	| newMembers |

	newMembers := members collect: [ :e | e copyWithoutTrait: aTrait ] thenReject: #isEmpty.

	newMembers ifEmpty: [ ^ (self class withAll: newMembers) ].

	^ (self class withAll: newMembers)
		preferedTrait: (preferedTrait copyWithoutTrait: aTrait);
		yourself
]

{ #category : 'comparing' }
TaPrecedenceComposition >> hash [

	^ super hash bitXor: preferedTrait hash
]

{ #category : 'testing' }
TaPrecedenceComposition >> isConflictingSelector: aSelector [

	"If the method is in the preferedTrait it is not a conflict"

	(preferedTrait methods anySatisfy: [ :each | each selector = aSelector and: [ each isRequired not ] ])
		ifTrue: [ ^ false ].

	^ super isConflictingSelector: aSelector
]

{ #category : 'accessing' }
TaPrecedenceComposition >> memberForSelector: aSelector [

	"I look first in the prefered trait if not in the other member"
	((preferedTrait selectors includes: aSelector) and: [ (preferedTrait compiledMethodAt: aSelector) isRequired not ]) ifTrue: [ ^ preferedTrait ].

	^ super memberForSelector: aSelector
]

{ #category : 'accessing' }
TaPrecedenceComposition >> preferedTrait [
	^ preferedTrait
]

{ #category : 'accessing' }
TaPrecedenceComposition >> preferedTrait: anObject [
	preferedTrait := anObject
]

{ #category : 'printing' }
TaPrecedenceComposition >> traitCompositionExpression [

	^  '(' , (super traitCompositionExpression) , ' withPrecedenceOf: ' , preferedTrait traitCompositionExpression , ')'
]
