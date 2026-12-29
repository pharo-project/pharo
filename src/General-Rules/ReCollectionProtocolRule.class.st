"
Checks code using the do: method instead of using the collect: or select: methods. This often occurs with new people writing code. The collect: and select: variants express the source code''s intentions better.

For example, I report the loop of

```
sizes := OrderedCollection new.
strings do: [ :each | sizes add: each size ]
```

and propose to rewrite it as `strings collect: [ :each | each size ] into: sizes`.

The code I propose must do the same as the loop, whatever the class of `strings`. This is why I do not propose `sizes addAll: (strings collect: [ :each | each size ])`: when `strings` is a Set, `collect:` answers a Set, which loses the equal sizes. I only report loops that fill a collection created next to them, see `isNewCollection:before:`.

I do not report a loop that mentions the collection it iterates, because it could change this collection. I cannot see a change made in another way, for example by a method that the loop calls. If such a loop removes elements, `select:thenDo:` and `reject:thenDo:` can skip elements or fail where `do:` does not.
"
Class {
	#name : 'ReCollectionProtocolRule',
	#superclass : 'ReNodeRewriteRule',
	#category : 'General-Rules-Coding Idiom Violation',
	#package : 'General-Rules',
	#tag : 'Coding Idiom Violation'
}

{ #category : 'accessing' }
ReCollectionProtocolRule class >> groupSelector [

	^ #codingIdiomViolationGroup
]

{ #category : 'accessing' }
ReCollectionProtocolRule class >> ruleName [
	^ 'Uses do: instead of collect: or select:''s'
]

{ #category : 'manifest' }
ReCollectionProtocolRule class >> uniqueIdentifierName [
	"This number should be unique and should change only when the rule completely change semantics"

	^'CollectionProtocolRule'
]

{ #category : 'hooks' }
ReCollectionProtocolRule >> afterCheck: aNode mappings: mappingDict [
	"Refuse the loops that the rewrite could change. The loop must fill the same collection from start to end, and must not mention the collection it iterates. Its value must not be used: `do:` answers the iterated collection, the rewrite may answer another one."

	| block collection object names |
	aNode isUsedAsReturnValue ifTrue: [ ^ false ].

	block := aNode arguments first.
	block containsReturn ifTrue: [ ^ false ].

	"`addAll:` is proposed when the block only adds its argument, `collect:into:` is not needed"
	(block statements size = 1 and: [ (mappingDict at: '`@arg' ifAbsent: [ nil ]) = block arguments first ]) ifTrue: [ ^ false ].

	collection := mappingDict at: '`@collection'.
	(collection isSelfOrSuperVariable or: [ block allChildren includes: collection ]) ifTrue: [ ^ false ].

	object := mappingDict at: '`object'.
	names := block allVariables collect: [ :each | each name ].
	^ (names occurrencesOf: object name) = 1 and: [ self isNewCollection: object name before: aNode ]
]

{ #category : 'initialization' }
ReCollectionProtocolRule >> initialize [

	super initialize.
	self
		replace: '`@collection do: [ :`each | `object add: `each ]'
		with: '`object addAll: `@collection';

		replace: '`@collection
					do: [:`each |
						| `@temps |
						`@.Statements.
						`object add: `@arg ]'
		with: '`@collection
					collect: [:`each |
						| `@temps |
						`@.Statements.
						`@arg ]
					into: `object';

		replace: '`@collection
						do: [ :`each |
							| `@temps |
							`@.Statements.
							`@condition ifTrue: [ `object add: `each ] ]'
		with: '`@collection
						select: [ :`each |
							| `@temps |
							`@.Statements.
							`@condition ]
						thenDo: [ :`each | `object add: `each ]';

		replace: '`@collection
						do: [ :`each |
							| `@temps |
							`@.Statements.
							`@condition ifFalse: [ `object add: `each ] ]'
		with: '`@collection
						reject: [ :`each |
							| `@temps |
							`@.Statements.
							`@condition ]
						thenDo: [ :`each | `object add: `each ]'
]

{ #category : 'testing' }
ReCollectionProtocolRule >> isNewCollection: aName before: aNode [
	"Answer whether the variable is declared next to the loop and only assigned once, before the loop, to a new collection of a class whose `addAll:` does the same as `add:` for each element. It is not the case of a Dictionary."

	| sequence assignments creation |
	sequence := aNode parent.
	(sequence isSequence and: [ sequence temporaryNames includes: aName ]) ifFalse: [ ^ false ].

	assignments := sequence allChildren select: [ :each | each isAssignment and: [ each variable name = aName ] ].
	(assignments size = 1 and: [ (sequence statements copyUpTo: aNode) includes: assignments first ]) ifFalse: [ ^ false ].

	creation := assignments first value.
	^ creation isMessage and: [
		  (#( new new: ) includes: creation selector) and: [
			  creation receiver isVariable and: [ #( OrderedCollection Set IdentitySet Bag ) includes: creation receiver name ] ] ]
]
