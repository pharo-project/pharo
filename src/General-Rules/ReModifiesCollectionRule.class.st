"
Checks for remove:''s of elements inside of collection iteration methods such as do:. These can cause the do: method to break since it will walk of the end of the collection. The common fix for this problem is to copy the collection before iterating over it.

For example turning

aCol do: [ :each |  ... aCol remove:... ]

into 

aCol copy do: [ :each |  ... aCol remove:... ]
"
Class {
	#name : 'ReModifiesCollectionRule',
	#superclass : 'ReNodeMatchRule',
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

	^ 'Checks for remove:''s of elements inside of collection iteration methods such as do:. '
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

{ #category : 'initialization' }
ReModifiesCollectionRule >> afterCheck: aNode mappings: mappingDict [
	^ self
		modifiesCollection: (mappingDict at: '`@collection')
		inAnyStatement: (mappingDict at: '`@.Statements')
]

{ #category : 'initialization' }
ReModifiesCollectionRule >> initialize [
	super initialize.
	self
		matchesAny: #(
			'`@collection do: [:`each | | `@temps | `@.Statements]'
			'`@collection collect: [:`each | | `@temps | `@.Statements]'
			'`@collection select: [:`each | | `@temps | `@.Statements]'
			'`@collection reject: [:`each | | `@temps | `@.Statements]'
			'`@collection inject: `@value into: [:`sum :`each | | `@temps | `@.Statements]')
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

	aStatementCollection do: [ :statement |
		statement nodesDo: [ :node |
			(node isMessage and: [
				 node receiver = aCollectionNode and: [
					 self modificationSelectors includes: node selector ] ])
				ifTrue: [ ^ true ] ] ].

	^ false
]
