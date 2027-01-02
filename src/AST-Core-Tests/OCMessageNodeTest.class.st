Class {
	#name : 'OCMessageNodeTest',
	#superclass : 'OCParseTreeTest',
	#category : 'AST-Core-Tests-Nodes',
	#package : 'AST-Core-Tests',
	#tag : 'Nodes'
}

{ #category : 'tests' }
OCMessageNodeTest >> testArgumentNamesForBinaryMessages [

	| tree message |
	tree := self parseMethod: 'test 1 + 2 '.
	message := tree sendNodes first.
	self assert: message argumentNames equals: #( '2' )
]

{ #category : 'tests' }
OCMessageNodeTest >> testArgumentNamesForKeywordMessages [

	| tree message |
	tree := self parseMethod: 'test self between: x + 2 and: (y foo: 3)'.
	message := tree sendNodes first.
	self assert: message argumentNames asArray equals: #( 'x + 2' '(y foo: 3)' )
]

{ #category : 'tests' }
OCMessageNodeTest >> testArgumentNamesForKeywordMessages1 [

	| tree message |
	tree := self parseMethod: 'test self between: 2 and: 3'.
	message := tree sendNodes first.
	self assert: message argumentNames asArray equals: #( '2' '3' )
]

{ #category : 'tests' }
OCMessageNodeTest >> testArgumentNamesForKeywordMessages2 [

	| tree message |
	tree := self parseMethod: 'test self between: x and: y'.
	message := tree sendNodes first.
	self assert: message argumentNames asArray equals: #( 'x' 'y' ).

	tree := self parseMethod: 'test self between: x and: y and: zzz'.
	message := tree sendNodes first.
	self assert: message argumentNames asArray equals: #( 'x' 'y' 'zzz' )
]

{ #category : 'tests' }
OCMessageNodeTest >> testArgumentNamesForUnaryMessages [

	| tree message |
	tree := self parseMethod: 'test 1 foo '.
	message := tree sendNodes first.
	self assert: message argumentNames equals: #(  )
]

{ #category : 'tests' }
OCMessageNodeTest >> testChildrenOfCascadedMessages [
	"The messages of a cascade share their receiver node: only the first one answers it as a child.
	https://github.com/pharo-project/pharo/issues/20034"

	| tree cascade messages |
	tree := self parseMethod: 'test ^ Dictionary new at: 1 put: x; at: 2 put: y; yourself'.
	cascade := tree body statements first value.
	messages := cascade messages.
	self assert: messages first children first identicalTo: cascade receiver.
	self assert: messages first children size equals: 3.
	self assert: messages second children asArray equals: messages second arguments asArray.
	self assert: messages third children isEmpty.
	self assert: cascade receiver children first identicalTo: cascade receiver receiver
]

{ #category : 'tests' }
OCMessageNodeTest >> testIntersectsInterval [

		| tree message |
		tree := self parseMethod: 'test self doit.'.
		self assert: 'test self doit.' size equals: 15.
		message := tree sendNodes first.
		self assert: (message intersectsInterval: (13 to: 14)).	" last 't' selected "
		self assert: (message intersectsInterval: (14 to: 13)).	" caret placed between 't' and '.' "
		self assert: (message intersectsInterval: (14 to: 15)).	" '.' selected "
		self deny:   (message intersectsInterval: (15 to: 14))	" caret placed after '.' "
]

{ #category : 'tests' }
OCMessageNodeTest >> testIsInlineToDo [
	| messageNode |
	messageNode := (OCParser parseExpression: '1 to: 2 by: 2 do: [:each |]').
	self assert: messageNode isInlineToDo.
	messageNode := (OCParser parseExpression: '1 to: 2 by: nil do: [:each |]').
	self deny: messageNode isInlineToDo
]

{ #category : 'tests' }
OCMessageNodeTest >> testIsInlined [
	"Every kind of message that is inlined, with the block as receiver, as argument or in an array"

	#( 'a ifTrue: [ 1 ]' 'a ifFalse: [ 1 ] ifTrue: [ 2 ]' 'a ifNil: [ 1 ]' 'a ifNil: [ 1 ] ifNotNil: [ :x | x ]'
		'a and: [ b ]' 'a or: [ b ]' '[ a ] whileTrue' '[ a ] whileFalse: [ b ]' '[ a ] repeat'
		'1 to: 5 do: [ :i | i ]' '1 to: 5 by: 2 do: [ :i | i ]' '3 timesRepeat: [ a ]'
		'a caseOf: { [ 1 ] -> [ 2 ] }' 'a caseOf: { [ 1 ] -> [ 2 ] } otherwise: [ 3 ]' ) do: [ :source |
		self assert: (self parseExpression: source) isInlined description: source ].

	#( 'a foo' 'a foo: 1' 'a ifTrue: b' 'a foo: [ 1 ]' '[ a ] value' 'a foo: { [ 1 ] -> [ 2 ] }'
		'a ifTrue: [ :x | x ]' '1 to: 5 do: b' ) do: [ :source |
		self deny: (self parseExpression: source) isInlined description: source ]
]

{ #category : 'tests' }
OCMessageNodeTest >> testSelectorAndArgumentNamesForComposedKeywords [
		| tree message |
		tree := self parseMethod: 'test self between: x and: y'.
		message := tree sendNodes first.
		self assert: message selectorAndArgumentNames equals: 'between: x and: y'.

		tree := self parseMethod: 'test self between: x and: y and: zzz'.
		message := tree sendNodes first.
		self assert: message selectorAndArgumentNames equals: 'between: x and: y and: zzz'
]

{ #category : 'tests' }
OCMessageNodeTest >> testSelectorAndArgumentNamesForComposedKeywordsAndComplexArgs [
		| tree message |
		tree := self parseMethod: 'test self between: x + 2 and: (y foo: 3)'.
		message := tree sendNodes first.
		self assert: message selectorAndArgumentNames equals: 'between: x + 2 and: (y foo: 3)'
]

{ #category : 'tests' }
OCMessageNodeTest >> testSelectorAndArgumentNamesForSimpleKeywords [
		| tree message |
		tree := self parseMethod: 'test self doit: 5'.
		message := tree sendNodes first.
		self assert: message selectorAndArgumentNames equals: 'doit: 5'
]

{ #category : 'tests' }
OCMessageNodeTest >> testSelectorAndArgumentNamesForUnary [
		| tree message |
		tree := self parseMethod: 'test self doit'.
		message := tree sendNodes first.
		self assert: message selectorAndArgumentNames equals: 'doit'
]

{ #category : 'tests' }
OCMessageNodeTest >> testSelectorInterval [
		| tree message |
		tree := self parseMethod: 'test self doit'.
		message := tree sendNodes first.
		self assert: message selectorInterval equals: (11 to: 14).
		tree := self parseMethod: 'test self doit: #nice with: 5'.
		message := tree sendNodes first.
		self assert: message selectorInterval equals: (11 to: 27)
]

{ #category : 'tests' }
OCMessageNodeTest >> testSelectorPartsForBinaryMessages [
	| tree message |
	tree := self parseMethod: 'test 1 + 2 '.
	message := tree sendNodes first.
	self assert: message selectorParts equals: #(#+)
]

{ #category : 'tests' }
OCMessageNodeTest >> testSelectorPartsForKeywordMessages [
		| tree message |
		tree := self parseMethod: 'test self doit: 5'.
		message := tree sendNodes first.
		self assert: message selectorParts equals: #(#doit:).

		tree := self parseMethod: 'test self between: 0 and: 5 '.
		message := tree sendNodes first.
		self assert: message selectorParts equals: #(#between: #and:)
]

{ #category : 'tests' }
OCMessageNodeTest >> testSelectorPartsForUnaryMessages [
		| tree message |
		tree := self parseMethod: 'test self doit'.
		message := tree sendNodes first.
		self assert: message selectorParts equals: #(#doit)
]

{ #category : 'tests' }
OCMessageNodeTest >> testStart [
	| tree message delta |

	tree := self parseMethod: 'test self doit.'.
	message := tree sendNodes first.

	self assert: message start equals: 6.
	self assert: message stop equals: 14.
	delta := message stop - message start.

	message start: 20.
	self assert: message start equals: 20.
	self assert: message stop equals: 20 + delta
]
