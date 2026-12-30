"
I test only the layout rules that `EFMinimalSpaceFormatter` changes. The rules it inherits are covered by the `EFTest` hierarchy.
The formatter gets a new `EFContext`, so the settings of the image do not change the results.
"
Class {
	#name : 'EFMinimalSpaceFormatterTest',
	#superclass : 'TestCase',
	#category : 'EnlumineurFormatter-Tests',
	#package : 'EnlumineurFormatter-Tests'
}

{ #category : 'helpers' }
EFMinimalSpaceFormatterTest >> assert: aString isFormattedAs: anExpectedString [

	| formatter |
	formatter := EFMinimalSpaceFormatter new.
	formatter installNewContext: EFContext new.
	self
		assert: (formatter format: (OCParser parseExpression: aString))
		equals: anExpectedString
]

{ #category : 'tests - assertions' }
EFMinimalSpaceFormatterTest >> testAssertionOfEightyColumnsStaysOnOneLine [

	| assertion |
	assertion := 'self assert: {1} equals: 3' format: { (String new: 57 withAll: $a) }.
	self assert: assertion size equals: 80.
	self assert: assertion isFormattedAs: assertion
]

{ #category : 'tests - assertions' }
EFMinimalSpaceFormatterTest >> testAssertionOfMoreThanEightyColumnsIsSplit [

	| name |
	name := String new: 58 withAll: $a.
	self
		assert: ('self assert: {1} equals: 3' format: { name })
		isFormattedAs: ('self
	assert: {1}
	equals: 3' format: { name })
]

{ #category : 'tests' }
EFMinimalSpaceFormatterTest >> testAssertionOnMultilineReceiverIsSplit [

	{ String cr. String lf. String crlf } do: [ :lineEnding |
		| receiver |
		receiver := '(self foo: ' , ('one' , lineEnding , 'two') printString , ')'.
		self
			assert: receiver , ' assert: 1 equals: 2'
			isFormattedAs: receiver , String newLine , String tab , 'assert: 1' , String newLine , String tab , 'equals: 2' ]
]

{ #category : 'tests - assertions' }
EFMinimalSpaceFormatterTest >> testAssertionWidthIncludesTheIndentation [
	"The assertion alone has 80 columns, but it is indented in the block."

	| name |
	name := String new: 57 withAll: $a.
	self
		assert: ('a do: [ :e | e foo. self assert: {1} equals: 3 ]' format: { name })
		isFormattedAs: ('a do: [ :e |
	e foo.
	self
		assert: {1}
		equals: 3 ]' format: { name })
]

{ #category : 'tests - assertions' }
EFMinimalSpaceFormatterTest >> testAssertionWithComposedBinaryMessageIsSplit [

	self assert: 'self assert: (a at: 1) + 2 equals: 3' isFormattedAs: 'self
	assert: (a at: 1) + 2
	equals: 3'
]

{ #category : 'tests - assertions' }
EFMinimalSpaceFormatterTest >> testAssertionWithComposedKeywordMessageIsSplit [

	self assert: 'self assert: (a at: b + 1) equals: 3' isFormattedAs: 'self
	assert: (a at: b + 1)
	equals: 3'
]

{ #category : 'tests - assertions' }
EFMinimalSpaceFormatterTest >> testAssertionWithOneArgumentKeywordMessageStaysOnOneLine [

	self assert: 'self assert: (a at: 1) equals: 3' isFormattedAs: 'self assert: (a at: 1) equals: 3'
]

{ #category : 'tests - assertions' }
EFMinimalSpaceFormatterTest >> testAssertionWithSimpleArgumentsStaysOnOneLine [

	self assert: 'self assert: result equals: 3' isFormattedAs: 'self assert: result equals: 3'
]

{ #category : 'tests - assertions' }
EFMinimalSpaceFormatterTest >> testAssertionWithTwoArgumentKeywordMessageIsSplit [

	self assert: 'self assert: (a padLeftTo: 3 with: $x) equals: 3' isFormattedAs: 'self
	assert: (a padLeftTo: 3 with: $x)
	equals: 3'
]

{ #category : 'tests - assertions' }
EFMinimalSpaceFormatterTest >> testAssertionWithUnaryAndBinaryArgumentsStaysOnOneLine [

	self assert: 'self assert: child extent abs equals: 0 @ 0' isFormattedAs: 'self assert: child extent abs equals: 0 @ 0'
]

{ #category : 'tests - assertions' }
EFMinimalSpaceFormatterTest >> testAssertionWithUnaryMessageSentToAKeywordMessageStaysOnOneLine [

	self assert: 'self assert: (a at: 1) size equals: 3' isFormattedAs: 'self assert: (a at: 1) size equals: 3'
]

{ #category : 'tests - assertions' }
EFMinimalSpaceFormatterTest >> testAssertionWithUnaryMessagesInsideABinaryMessageStaysOnOneLine [

	self assert: 'self assert: a run size equals: a nodes size // b size' isFormattedAs: 'self assert: a run size equals: a nodes size // b size'
]

{ #category : 'tests - assertions' }
EFMinimalSpaceFormatterTest >> testAssertionWithUnaryMessagesInsideAKeywordMessageStaysOnOneLine [

	self assert: 'self assert: (a headers at: b size) equals: 3' isFormattedAs: 'self assert: (a headers at: b size) equals: 3'
]

{ #category : 'tests' }
EFMinimalSpaceFormatterTest >> testAssignedMessageIsIndentedWithTabsOnly [

	self assert: 'result := a copyFrom: 1 to: 5' isFormattedAs: 'result := a
	copyFrom: 1
	to: 5'
]

{ #category : 'tests - binary messages' }
EFMinimalSpaceFormatterTest >> testBlockInAContinuationLineIsIndentedFromThatLine [

	| name |
	name := String new: 70 withAll: $a.
	self
		assert: ('^ {1} , ({1} collect: [ :e | e foo. e bar ])' format: { name })
		isFormattedAs: ('^ {1}
	, ({1} collect: [ :e |
		e foo.
		e bar ])' format: { name })
]

{ #category : 'tests - assertions' }
EFMinimalSpaceFormatterTest >> testCascadedAssertionOfMoreThanEightyColumnsStaysOnOneLine [
	"A cascaded message follows the rule of the nested messages, whose limit is maxLineLength."

	| name |
	name := String new: 80 withAll: $a.
	self
		assert: ('self assert: {1} equals: 3; yourself' format: { name })
		isFormattedAs: ('self
	assert: {1} equals: 3;
	yourself' format: { name })
]

{ #category : 'tests' }
EFMinimalSpaceFormatterTest >> testCascadedMessageStaysOnOneLineWhenItFits [

	self assert: 'a foo: 1; at: 1 put: 2; yourself' isFormattedAs: 'a
	foo: 1;
	at: 1 put: 2;
	yourself'
]

{ #category : 'tests' }
EFMinimalSpaceFormatterTest >> testCascadedMessageWithMultilineArgumentHasAnExtraTab [

	self assert: 'a foo: 1; at: 1 put: [ :e | e foo. e bar ]; yourself' isFormattedAs: 'a
	foo: 1;
	at: 1
		put: [ :e |
			e foo.
			e bar ];
	yourself'
]

{ #category : 'tests - dynamic arrays' }
EFMinimalSpaceFormatterTest >> testDynamicArrayOfExpressionsHasOneElementPerLineWithOneTab [

	self assert: '^ { a foo. b bar }' isFormattedAs: '^ {
	a foo.
	b bar }'
]

{ #category : 'tests - binary messages' }
EFMinimalSpaceFormatterTest >> testLongBinaryMessageContinuesWithOneTab [

	| name |
	name := String new: 70 withAll: $a.
	self
		assert: ('^ {1} , {1}' format: { name })
		isFormattedAs: ('^ {1}
	, {1}' format: { name })
]

{ #category : 'tests - binary messages' }
EFMinimalSpaceFormatterTest >> testLongBinaryMessageInABlockContinuesWithOneTab [

	| name |
	name := String new: 70 withAll: $a.
	self
		assert: ('a ifNil: [ {1} , {1} ]' format: { name })
		isFormattedAs: ('a ifNil: [
	{1}
		, {1} ]' format: { name })
]

{ #category : 'tests - binary messages' }
EFMinimalSpaceFormatterTest >> testLongBinaryMessagesContinueOnTheSameLevel [

	| name |
	name := String new: 70 withAll: $a.
	self
		assert: ('x := {1} , {1} , {1}' format: { name })
		isFormattedAs: ('x := {1}
	, {1}
	, {1}' format: { name })
]

{ #category : 'tests - messages' }
EFMinimalSpaceFormatterTest >> testLongBlockBodyOnANewLineIsIndented [
	"The block alone fits on a line, but not after the start of its message."

	| name |
	name := String new: 115 withAll: $a.
	self
		assert: ('1 to: 10 do: [ :i | {1} foo ]' format: { name })
		isFormattedAs: ('1 to: 10 do: [ :i |
	{1} foo ]' format: { name })
]

{ #category : 'tests - dynamic arrays' }
EFMinimalSpaceFormatterTest >> testLongDynamicArrayInAKeywordMessageContinuesWithOneTab [

	| name |
	name := String new: 70 withAll: $a.
	self
		assert: ('self foo: \{ #{1}. #{1} } bar: 3' format: { name })
		isFormattedAs: ('self
	foo: \{ #{1}.
		#{1} }
	bar: 3' format: { name })
]

{ #category : 'tests - dynamic arrays' }
EFMinimalSpaceFormatterTest >> testLongDynamicArrayOfLiteralsContinuesWithOneTab [

	| name |
	name := String new: 70 withAll: $a.
	self
		assert: ('^ \{ #{1}. #{1} }' format: { name })
		isFormattedAs: ('^ \{ #{1}.
	#{1} }' format: { name })
]

{ #category : 'tests - literal arrays' }
EFMinimalSpaceFormatterTest >> testLongLiteralArrayContinuesWithOneTab [

	| name |
	name := String new: 70 withAll: $a.
	self
		assert: ('^ #( #{1} #{1} )' format: { name })
		isFormattedAs: ('^ #( #{1}
	#{1} )' format: { name })
]

{ #category : 'tests - literal arrays' }
EFMinimalSpaceFormatterTest >> testLongLiteralArrayInAKeywordMessageContinuesWithOneTab [

	| name |
	name := String new: 70 withAll: $a.
	self
		assert: ('self foo: #( #{1} #{1} ) bar: 3' format: { name })
		isFormattedAs: ('self
	foo: #( #{1}
		#{1} )
	bar: 3' format: { name })
]

{ #category : 'tests - literal arrays' }
EFMinimalSpaceFormatterTest >> testLongNestedLiteralArraysContinueOnTheSameLevel [
	"The two arrays open on the same line, so they share one tab."

	| name |
	name := String new: 70 withAll: $a.
	self
		assert: ('#( #( #{1} #{1} ) #{1} )' format: { name })
		isFormattedAs: ('#( #( #{1}
	#{1} )
	#{1} )' format: { name })
]

{ #category : 'tests' }
EFMinimalSpaceFormatterTest >> testMessageOfOneArgumentStaysOnOneLine [

	self assert: 'a do: [ :e | e foo ]' isFormattedAs: 'a do: [ :e | e foo ]'
]

{ #category : 'tests' }
EFMinimalSpaceFormatterTest >> testMessageOfTwoArgumentsHasOneKeywordPerLine [

	self assert: 'a at: 1 put: 2' isFormattedAs: 'a
	at: 1
	put: 2'
]

{ #category : 'tests' }
EFMinimalSpaceFormatterTest >> testMultiLineMessagesAreSplitWhenNested [

	self assert: 'stream print: (a ifTrue: [ 1 ] ifFalse: [ 2 ])' isFormattedAs: 'stream print: (a
	ifTrue: [ 1 ]
	ifFalse: [ 2 ])'
]

{ #category : 'tests' }
EFMinimalSpaceFormatterTest >> testNestedMessageStaysOnOneLineWhenItFits [

	self assert: 'self foo: (a at: 1 put: 2) bar: 3' isFormattedAs: 'self
	foo: (a at: 1 put: 2)
	bar: 3'
]

{ #category : 'tests' }
EFMinimalSpaceFormatterTest >> testNestedMessageThatIsTooLongIsSplit [

	| name |
	name := String new: 70 withAll: $a.
	self
		assert: ('self foo: (x at: {1} put: {1})' format: { name })
		isFormattedAs: ('self foo: (x
	at: {1}
	put: {1})' format: { name })
]

{ #category : 'tests' }
EFMinimalSpaceFormatterTest >> testNestedMessageWithMultilineArgumentIsSplit [

	self assert: 'total := (items inject: 0 into: [ :sum :each | self log: each. sum + each price ]) + tax' isFormattedAs: 'total := (items
	inject: 0
	into: [ :sum :each |
		self log: each.
		sum + each price ]) + tax'
]

{ #category : 'tests - assertions' }
EFMinimalSpaceFormatterTest >> testOneArgumentAssertionOfMoreThanEightyColumnsStaysOnOneLine [

	| assertion |
	assertion := 'self assert: {1} = 3' format: { (String new: 80 withAll: $a) }.
	self assert: assertion isFormattedAs: assertion
]

{ #category : 'tests' }
EFMinimalSpaceFormatterTest >> testOneLineMessagesAreNotSplit [

	self assert: '1 to: 10 do: [ :i | self foo: i. self bar: i ]' isFormattedAs: '1 to: 10 do: [ :i |
	self foo: i.
	self bar: i ]'
]

{ #category : 'tests' }
EFMinimalSpaceFormatterTest >> testReturnedMessageIsIndentedWithTabsOnly [

	self assert: '^ a copyFrom: 1 to: 5' isFormattedAs: '^ a
	copyFrom: 1
	to: 5'
]

{ #category : 'tests' }
EFMinimalSpaceFormatterTest >> testStatementInABlockIsSplit [

	self assert: 'a do: [ :e | e at: 1 put: 2 ]' isFormattedAs: 'a do: [ :e |
	e
		at: 1
		put: 2 ]'
]
