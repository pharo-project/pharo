"
I test where `EFFormatter` writes the comments of a method: none is lost, merged with another one, glued to the code or moved away from the code it is next to.
I use the default settings. The tests of each kind of expression cover the comment settings.
"
Class {
	#name : 'EFCommentTest',
	#superclass : 'EFTest',
	#category : 'EnlumineurFormatter-Tests',
	#package : 'EnlumineurFormatter-Tests'
}

{ #category : 'helpers' }
EFCommentTest >> assertBody: aString isFormattedAs: expectedString [
	"The expected layout is stable: formatting it again does not change it."

	self assert: (self formatBody: aString) equals: expectedString.
	self assert: (self formatBody: expectedString) equals: expectedString
]

{ #category : 'configurations' }
EFCommentTest >> defaultConfiguration [

	^ self contextClass new
]

{ #category : 'helpers' }
EFCommentTest >> formatBody: aString [
	"Answer the body of a method once formatted, without its selector."

	| header |
	header := 'foo' , String cr , String cr , String tab.
	^ (self newFormatter format: (self parserClass parseMethod: header , aString)) allButFirst: header size
]

{ #category : 'running' }
EFCommentTest >> setUp [

	super setUp.
	configurationSelector := #defaultConfiguration
]

{ #category : 'tests' }
EFCommentTest >> testArgumentInParenthesesWithoutCommentIsNotIndentedMore [

	self assertBody: '^ (a = b
		   ifTrue: [ #( #x ) ]
		   ifFalse: [ #(  ) ]) , (c = d
		   ifTrue: [ #( #y ) ]
		   ifFalse: [ #(  ) ])' isFormattedAs: '^ (a = b
		   ifTrue: [ #( #x ) ]
		   ifFalse: [ #(  ) ]) , (c = d
		   ifTrue: [ #( #y ) ]
		   ifFalse: [ #(  ) ])'
]

{ #category : 'tests' }
EFCommentTest >> testBlankLineBetweenCommentsIsKept [

	self assertBody: '| a |
	"one"

	"two"
	a foo' isFormattedAs: '| a |
	"one"

	"two"
	a foo'
]

{ #category : 'tests' }
EFCommentTest >> testCommentAfterABlockStaysAfterIt [

	self assertBody: 'a foo: [ b ] "one" + c' isFormattedAs: 'a foo: [ b ] "one" + c'
]

{ #category : 'tests' }
EFCommentTest >> testCommentAfterAReceiverStaysThere [

	self assertBody: '^ a "why" foo' isFormattedAs: '^ a "why" foo'
]

{ #category : 'tests' }
EFCommentTest >> testCommentAfterAReturnCaretStaysThere [

	self assertBody: '^ "why" a foo' isFormattedAs: '^ "why" a foo'
]

{ #category : 'tests' }
EFCommentTest >> testCommentAfterParenthesesEndingAStatementIsKept [

	self assertBody: 'a foo: (b at: c "one"). "two"
	b bar: (c at: d) "three"' isFormattedAs: 'a foo: (b at: c "one"). "two"
	b bar: (c at: d) "three"'
]

{ #category : 'tests - blocks' }
EFCommentTest >> testCommentAloneAtTheStartOfABlockStaysAlone [

	self assertBody: 'a do: [ :e |
		"why"
		e foo ]' isFormattedAs: 'a do: [ :e |
		"why"
		e foo ]'
]

{ #category : 'tests - arrays' }
EFCommentTest >> testCommentAloneAtTheStartOfADynamicArrayStaysAlone [

	self assertBody: '^ {
		  "one"
		  a foo }' isFormattedAs: '^ {
		  "one"
		  a foo }'
]

{ #category : 'tests' }
EFCommentTest >> testCommentAloneBeforeACascadedMessageStaysAlone [

	self assertBody: 'a
		foo;
		"why"
		bar' isFormattedAs: 'a
		foo;
		"why"
		bar'
]

{ #category : 'tests' }
EFCommentTest >> testCommentAloneBeforeTheFirstCascadedMessageStaysThere [

	self assertBody: 'a
		"one"
		foo;
		"two"
		bar' isFormattedAs: 'a
		"one"
		foo;
		"two"
		bar'
]

{ #category : 'tests' }
EFCommentTest >> testCommentAloneBetweenAReceiverAndASelectorStaysAlone [

	self assertBody: 'a = b
		"why"
		or: [ c ]' isFormattedAs: 'a = b
		"why"
		or: [ c ]'
]

{ #category : 'tests - messages' }
EFCommentTest >> testCommentAloneBetweenTwoKeywordsStaysAlone [

	self assertBody: 'a
		foo: 1
		"why"
		bar: 2' isFormattedAs: 'a
		foo: 1
		"why"
		bar: 2'
]

{ #category : 'tests - blocks' }
EFCommentTest >> testCommentAloneInABlockIsKept [

	self assertBody: 'a do: [ "why" ]' isFormattedAs: 'a do: [ "why" ]'
]

{ #category : 'tests - blocks' }
EFCommentTest >> testCommentAtTheStartOfABlockStaysOnTheSameLine [

	self assertBody: 'a do: [ :e | "why" e foo ]' isFormattedAs: 'a do: [ :e | "why" e foo ]'
]

{ #category : 'tests - arrays' }
EFCommentTest >> testCommentAtTheStartOfADynamicArrayStaysThere [

	self assertBody: '^ { "one"
		  a foo.
		  b }' isFormattedAs: '^ { "one"
		  a foo.
		  b }'
]

{ #category : 'tests' }
EFCommentTest >> testCommentBeforeACascadeInParenthesesIsWrittenOnce [

	self assertBody: '^ a foo: "why" (b
		   bar;
		   baz)' isFormattedAs: '^ a foo: "why" (b
		   bar;
		   baz)'
]

{ #category : 'tests' }
EFCommentTest >> testCommentBeforeACascadedMessageStaysOnItsLine [

	self assertBody: 'a
		foo;
		"why" bar' isFormattedAs: 'a
		foo;
		"why" bar'
]

{ #category : 'tests - arrays' }
EFCommentTest >> testCommentEndingALiteralArrayDoesNotSplitTheNextMessage [

	self assertBody: '^ #( 1 "one"
	     2 "two"
		) foo' isFormattedAs: '^ #( 1 "one"
	     2 "two" ) foo'
]

{ #category : 'tests - blocks' }
EFCommentTest >> testCommentEndingTheHeadOfABlockStaysThere [

	self assertBody: 'a do: [ :e | "why"
		e foo ]' isFormattedAs: 'a do: [ :e | "why"
		e foo ]'
]

{ #category : 'tests' }
EFCommentTest >> testCommentEndingTheLineOfAReceiverStaysThere [

	self assertBody: 'a foo "why"
		+ b' isFormattedAs: 'a foo "why"
		+ b'
]

{ #category : 'tests - arrays' }
EFCommentTest >> testCommentInALiteralByteArrayStaysThere [

	self assertBody: '^ #[ 1 "one" 2 ]' isFormattedAs: '^ #[ 1 "one" 2 ]'
]

{ #category : 'tests' }
EFCommentTest >> testCommentInsideParenthesesStaysInside [

	self assertBody: '^ (a at: b "one") * "two" (c - d) "three" foo' isFormattedAs: '^ (a at: b "one") * "two" (c - d) "three" foo'
]

{ #category : 'tests' }
EFCommentTest >> testCommentOfAMethodArgumentIsKept [

	self
		assert: (self newFormatter format: (self parserClass parseMethod: 'foo: a "one" bar: b

	^ a')) lines first
		equals: 'foo: a "one" bar: b'
]

{ #category : 'tests' }
EFCommentTest >> testCommentOfTheLastStatementStaysAfterIt [

	self assertBody: 'a foo. "one"

	b bar: c "two"' isFormattedAs: 'a foo. "one"

	b bar: c "two"'
]

{ #category : 'tests - arrays' }
EFCommentTest >> testCommentOfTheOnlyElementOfADynamicArrayIsKept [

	self assertBody: '^ { a foo "one" }' isFormattedAs: '^ { a foo "one" }'
]

{ #category : 'tests' }
EFCommentTest >> testCommentsAfterCascadedMessagesStayThere [

	self assertBody: 'a
		foo; "one"
		bar: 1 "two";
		baz "three";
		yourself. "four"
	b' isFormattedAs: 'a
		foo; "one"
		bar: 1 "two";
		baz "three";
		yourself. "four"
	b'
]

{ #category : 'tests' }
EFCommentTest >> testCommentsAroundAnAssignmentStayThere [

	self assertBody: 'a "one" := "two" 3. "three"' isFormattedAs: 'a "one" := "two" 3 "three"'
]

{ #category : 'tests - pragmas' }
EFCommentTest >> testCommentsAroundPragmasStayThere [

	self assertBody: '<foo>
	"two"

	<bar: 1> "three"
	"four"

	a foo' isFormattedAs: '<foo>
	"two"

	<bar: 1> "three"
	"four"

	a foo'
]

{ #category : 'tests' }
EFCommentTest >> testCommentsBetweenUnaryMessagesStayThere [

	self assertBody: '^ a foo "one" bar "two" baz' isFormattedAs: '^ a foo "one" bar "two" baz'
]

{ #category : 'tests - arrays' }
EFCommentTest >> testCommentsInADynamicArrayOfLiteralsAreKept [

	self assertBody: '^ {
		  1. "one"
		  2 "two" }' isFormattedAs: '^ {
		  1. "one"
		  2 "two" }'
]

{ #category : 'tests - arrays' }
EFCommentTest >> testCommentsInALiteralArrayStayNextToTheirElement [

	self assertBody: '^ #( "zero" 1 "one" 2 "two" )' isFormattedAs: '^ #( "zero" 1 "one" 2 "two" )'
]

{ #category : 'tests - arrays' }
EFCommentTest >> testCommentsInNestedLiteralArraysStayThere [

	self assertBody: '^ #( #( 1 "one" ) "two" #( 2 #( 3 "three" ) "four" ) )' isFormattedAs: '^ #( #( 1 "one" ) "two" #( 2 #( 3 "three" ) "four" ) )'
]

{ #category : 'tests' }
EFCommentTest >> testCommentsOfBinaryMessageStayThere [

	self assertBody: '^ a "one" + "two" b' isFormattedAs: '^ a "one" + "two" b'
]

{ #category : 'tests' }
EFCommentTest >> testConsecutiveCommentsAreNotMerged [

	self assertBody: '| a |
	"one"
	"two"
	a foo' isFormattedAs: '| a |
	"one"
	"two"
	a foo'
]

{ #category : 'tests - blocks' }
EFCommentTest >> testConsecutiveCommentsAtTheStartOfABlockAreNotMerged [

	self assertBody: 'a do: [
		"one"
		"two"
		b foo ]' isFormattedAs: 'a do: [
		"one"
		"two"
		b foo ]'
]

{ #category : 'tests' }
EFCommentTest >> testConsecutiveCommentsOnTheSameLineAreNotMerged [

	self assertBody: '| a |
	"one" "two"
	a foo' isFormattedAs: '| a |
	"one" "two"
	a foo'
]

{ #category : 'tests - arrays' }
EFCommentTest >> testLinesEndedByACommentInALiteralArrayAreKept [

	self assertBody: '^ #( 1 "one"
	     2 "two"
	     "three"
	     3 4 )' isFormattedAs: '^ #( 1 "one"
	     2 "two"
	     "three"
	     3 4 )'
]

{ #category : 'tests - messages' }
EFCommentTest >> testMessageWithACommentAfterItsLastArgumentIsNotSplit [

	self assertBody: 'a foo: 1 bar: 2 "two"' isFormattedAs: 'a foo: 1 bar: 2 "two"'
]

{ #category : 'tests - messages' }
EFCommentTest >> testMessageWithACommentBeforeItsSecondArgumentIsSplit [

	self assertBody: 'a foo: 1 bar: "two" 2' isFormattedAs: 'a
		foo: 1
		bar: "two" 2'
]

{ #category : 'tests - messages' }
EFCommentTest >> testMessageWithACommentBetweenItsArgumentsIsSplit [

	self assertBody: 'a foo: 1 "one" bar: 2 "two"' isFormattedAs: 'a
		foo: 1 "one"
		bar: 2 "two"'
]
