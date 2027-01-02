"
Checks for modifications of a collection inside of collection iteration methods such as do:, reverseDo:, select:thenCollect:, etc. These can cause the iteration to break or skip elements since it mutates the collection while traversing it. The common fix for this problem is to copy the collection before iterating over it.

For example turning

aCol do: [ :each |  ... aCol remove:... ]

into

aCol copy do: [ :each |  ... aCol remove:... ]
"
Class {
	#name : 'ReModifiesCollectionRule',
	#superclass : 'ReNodeBasedRule',
	#instVars : [
		'iterationBlockIndices'
	],
	#category : 'General-Rules-Potential Bugs',
	#package : 'General-Rules',
	#tag : 'Potential Bugs'
}

{ #category : 'accessing' }
ReModifiesCollectionRule class >> groupSelector [

	^ #potentialBugsGroup
]

{ #category : 'accessing' }
ReModifiesCollectionRule class >> rationale [

	^ 'Checks for modifications of elements inside of collection iteration methods such as do:. '
]

{ #category : 'accessing' }
ReModifiesCollectionRule class >> ruleName [
	^ 'Modifies collection while iterating over it'
]

{ #category : 'manifest' }
ReModifiesCollectionRule class >> uniqueIdentifierName [
	"This number should be unique and should change only when the rule completely change semantics"

	^'ModifiesCollectionRule'
]

{ #category : 'running' }
ReModifiesCollectionRule >> basicCheck: aNode [

	| blockIndices keyOrIndexArgPosition |
	aNode isMessage ifFalse: [ ^ false ].
	blockIndices := iterationBlockIndices
		                at: aNode selector
		                ifAbsent: [ ^ false ].
	keyOrIndexArgPosition := self indexOrKeyArgumentPositionFor: aNode selector.
	^ blockIndices anySatisfy: [ :index |
		  | blockNode safeKeyNode |
		  blockNode := aNode arguments at: index.
		  blockNode isBlock and: [
			  safeKeyNode := (keyOrIndexArgPosition notNil and: [
				                  blockNode arguments size >= keyOrIndexArgPosition ])
				                 ifTrue: [ blockNode arguments at: keyOrIndexArgPosition ]
				                 ifFalse: [ nil ].
			  self
				  modifiesCollection: aNode receiver
				  inAnyStatement: blockNode body statements
				  ignoringAtPutKey: safeKeyNode ] ]
]

{ #category : 'private' }
ReModifiesCollectionRule >> indexOrKeyArgumentPositionFor: aSelector [

	(#( #collectWithIndex: #doWithIndex: #withIndexCollect: #withIndexDo: ) includes: aSelector)
		ifTrue: [ ^ 2 ].
	(#( #keysAndValuesDo: #keysDo: ) includes: aSelector)
		ifTrue: [ ^ 1 ].
	^ nil
]

{ #category : 'initialization' }
ReModifiesCollectionRule >> initialize [

	super initialize.
	iterationBlockIndices := IdentityDictionary newFrom: {
		                         (#allSatisfy: -> #( 1 )).
		                         (#anySatisfy: -> #( 1 )).
		                         (#associationsDo: -> #( 1 )).
		                         (#collect: -> #( 1 )).
		                         (#collect:thenDo: -> #( 1 2 )).
		                         (#collect:thenReject: -> #( 1 2 )).
		                         (#collect:thenSelect: -> #( 1 2 )).
		                         (#collectWithIndex: -> #( 1 )).
		                         (#combinations:atATimeDo: -> #( 2 )).
		                         (#count: -> #( 1 )).
		                         (#detect: -> #( 1 )).
		                         (#detect:ifFound: -> #( 1 )).
		                         (#detect:ifFound:ifNone: -> #( 1 )).
		                         (#detect:ifNone: -> #( 1 )).
		                         (#detectMax: -> #( 1 )).
		                         (#detectMin: -> #( 1 )).
		                         (#do: -> #( 1 )).
		                         (#do:separatedBy: -> #( 1 2 )).
		                         (#do:without: -> #( 1 )).
		                         (#doWithIndex: -> #( 1 )).
		                         (#findFirst: -> #( 1 )).
		                         (#findLast: -> #( 1 )).
		                         (#flatCollect: -> #( 1 )).
		                         (#flatCollectAsSet: -> #( 1 )).
		                         (#fold: -> #( 1 )).
		                         (#from:to:do: -> #( 3 )).
		                         (#groupedBy: -> #( 1 )).
		                         (#groupedBy:having: -> #( 1 )).
		                         (#inject:into: -> #( 2 )).
		                         (#keysAndValuesDo: -> #( 1 )).
		                         (#keysDo: -> #( 1 )).
		                         (#noneSatisfy: -> #( 1 )).
		                         (#pairsDo: -> #( 1 )).
		                         (#permutationsDo: -> #( 1 )).
		                         (#piecesCutWhere: -> #( 1 )).
		                         (#reduce: -> #( 1 )).
		                         (#reject: -> #( 1 )).
		                         (#reject:thenCollect: -> #( 1 2 )).
		                         (#reject:thenDo: -> #( 1 2 )).
		                         (#removeAllSuchThat: -> #( 1 )).
		                         (#reverseDo: -> #( 1 )).
		                         (#select: -> #( 1 )).
		                         (#select:thenCollect: -> #( 1 2 )).
		                         (#select:thenDo: -> #( 1 2 )).
		                         (#valuesDo: -> #( 1 )).
		                         (#with:collect: -> #( 2 )).
		                         (#with:do: -> #( 2 )).
		                         (#withIndexCollect: -> #( 1 )).
		                         (#withIndexDo: -> #( 1 )) }
]

{ #category : 'private' }
ReModifiesCollectionRule >> modificationSelectors [

	^ #( #add: #add:after: #add:afterIndex: #add:before: #add:beforeIndex:
	     #add:withOccurrences: #addAll: #addAllFirst: #addAllFirstUnlessPresent:
	     #addAllLast: #addFirst: #addIfNotPresent: #addIfNotPresent:ifPresentDo:
	     #addLast: #at:ifAbsentPut: #at:put: #remove: #remove:ifAbsent:
	     #removeAll #removeAll: #removeAllFoundIn: #removeAllSuchThat:
	     #removeAt: #removeDuplicates #removeFirst #removeFirst: #removeIndex:
	     #removeKey: #removeKey:ifAbsent: #removeLast #removeLast:
	     #removeLink: #removeLink:ifAbsent: #reset )
]

{ #category : 'private' }
ReModifiesCollectionRule >> modifiesCollection: aCollectionNode inAnyStatement: aStatementCollection [

	^ self
		  modifiesCollection: aCollectionNode
		  inAnyStatement: aStatementCollection
		  ignoringAtPutKey: nil
]

{ #category : 'private' }
ReModifiesCollectionRule >> modifiesCollection: aCollectionNode inAnyStatement: aStatementCollection ignoringAtPutKey: aVariableNode [

	aStatementCollection do: [ :statement |
		statement nodesDo: [ :node |
			(node isMessage and: [
				 node receiver = aCollectionNode and: [
					 (self modificationSelectors includes: node selector) and: [
						 (node selector == #at:put: and: [
							  aVariableNode notNil and: [
								  node arguments first = aVariableNode ] ]) not ] ] ])
				ifTrue: [ ^ true ] ] ].

	^ false
]
