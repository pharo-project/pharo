"
I represent the layout of source code where a keyword message with two or more arguments has one keyword per line, and where lines are indented with tabs only, never with alignment spaces. I am an `EFFormatter`: I format a method or an expression with `format:`, and I share its settings and its context.

## Examples

```
EFMinimalSpaceFormatter exampleKeywordMessages
```

## Layout Rules

The first rule that applies to a message wins.

1. The messages of the `oneLineMessages` setting (`to:do:`...) are never split, and those of the `multiLineMessages` setting (`ifTrue:ifFalse:`, `on:do:`...) always are.
2. A message with one argument, such as `do:`, keeps the layout of `EFFormatter`.
3. An `assert:equals:` message stays on one line when the line fits in 80 columns, indentation included, and both arguments are simple.
4. A message that is a statement, possibly returned or assigned, is split: one keyword per line, with one tab. The statements of a block are statements too.
5. A message nested in another expression, or in a cascade, stays on one line when it fits entirely. Otherwise it is split. In a cascade, the keywords after the first one get an extra tab.
6. A binary message that does not fit continues on the next line, with one tab before its selector. In a chain, all these lines have the same indentation.

An argument is simple when it is one of these:
- a variable or a literal, possibly followed by unary messages: `child extent abs`;
- a binary message, or a keyword message with one argument, whose receiver and argument are of the first kind: `nodes size // 2`, `response headers at: #location`;
- one of the previous ones followed by unary messages: `(a at: 1) size`.

So an assertion is split when a binary or keyword message is composed of other binary or keyword messages, as in `(a at: 1) + 2`, or when a keyword message has several arguments, as in `a padLeftTo: 3 with: $x`.

A literal array, or a dynamic array of literals, that does not fit continues on the next line, with one tab. The other dynamic arrays with several elements have one element per line, with one tab. The arrays that open on the same line share this tab.

Every line is indented with tabs only, also after `^` and `:=`. The header of a method does not change.

## Before and After

Before is the layout of `EFFormatter` with its default settings, after is mine.

Assignment: no alignment spaces, so renaming `w1` does not move the next lines.

```
""before""
w1 := WideString
	      with: (Unicode value: 402)
	      with: $a
	      with: (Unicode value: 400)
	      with: $b

""after""
w1 := WideString
	with: (Unicode value: 402)
	with: $a
	with: (Unicode value: 400)
	with: $b
```

Return.

```
""before""
^ n odd
	  ifTrue: [ n ]
	  ifFalse: [ n + 1 ]

""after""
^ n odd
	ifTrue: [ n ]
	ifFalse: [ n + 1 ]
```

Statement with a nested message, which stays on one line.

```
""before""
self foo: (a at: 1 put: 2) bar: 3

""after""
self
	foo: (a at: 1 put: 2)
	bar: 3
```

Cascade.

```
""before""
collection := (Float32Array new: 2)
	              at: 1 put: element;
	              at: 2 put: element;
	              yourself

""after""
collection := (Float32Array new: 2)
	at: 1 put: element;
	at: 2 put: element;
	yourself
```

Cascaded message that does not fit on one line.

```
""before""
a
	foo: 1;
	at: 1 put: [ :e |
		e foo.
		e bar ];
	yourself

""after""
a
	foo: 1;
	at: 1
		put: [ :e |
			e foo.
			e bar ];
	yourself
```

Block as argument.

```
""before""
self assert: string expandMacros equals: (String streamContents: [ :stream |
	 stream
		 nextPut: Character tab;
		 nextPut: Character cr ])

""after""
self
	assert: string expandMacros
	equals: (String streamContents: [ :stream |
		stream
			nextPut: Character tab;
			nextPut: Character cr ])
```

Assertions: the first two have simple arguments, the last one does not.

```
""before""
self assert: child extent equals: 0 @ 0.
self assert: (response headers at: #location) equals: url.
self assert: (string padLeftTo: 3 with: $x) equals: result

""after""
self assert: child extent equals: 0 @ 0.
self assert: (response headers at: #location) equals: url.
self
	assert: (string padLeftTo: 3 with: $x)
	equals: result
```

## Line Widths

Two limits decide whether an expression stays on one line.

- `maxCompactLineLength`, 80 columns, only applies to the statements of `compactMessages`, such as `assert:equals:`, whose arguments are simple. It tells whether the line is short enough to be read in a list of assertions. A tab counts as 4 columns. It is part of this layout, not a setting.
- `maxLineLength`, a setting shared with `EFFormatter`, applies to the nested messages, the messages with one argument and the binary messages. It tells whether the line can hold the expression. A tab counts as 1 character.

Consequences:
- An assertion wider than 80 columns is split, while a message with one argument of the same width, such as `self assert: a = b`, stays on one line up to `maxLineLength`.
- In a list of similar assertions, some can be split and others not, because one of them is a column too wide.
- The indentation counts more for assertions: each level takes 4 columns of the 80, so an assertion can be split once it is moved inside a block.
- An assertion in a cascade is laid out as a nested message: its limit is `maxLineLength`.
- Changing `maxLineLength` does not change the limit of the assertions, even when it is below 80.

A single limit does not work well. With only `maxLineLength`, long assertions stay on one line and `equals:` is hard to find. With only 80 columns, much more ordinary code is split.

## Design Rationale

- Lines are never aligned on the text above them, such as the receiver after `x := ` or `^ `. The indentation does not depend on the length of a name, so renaming a variable does not change the lines that follow.
- A nested message stays on one line when it fits, so that a short argument is still read as a unit.
- In a cascade, each message already starts on its own line, so a cascaded message is treated as a nested one. Without the extra tab, its next keywords would look like other messages of the cascade.
- Short assertions stay on one line so that a list of them can be read as a table. Unary messages do not count as composition, because `response headers` reads almost like a variable.
- This is a subclass rather than new settings of `EFFormatter`, so that a package can try this layout without changing the layout of the others.

## Usage

A package uses me when its manifest answers me in `formatter` (see `PackageManifest class>>formatter`). `OCProgramNode class>>formatterClass:` makes me the formatter of the packages that do not choose one.

An instance keeps the state of the formatting in progress. Create one per formatting and do not share it between processes.

To keep other messages on one line when they are short, add their selectors to `compactMessages`. `maxCompactLineLength` answers the limit of 80 columns, and `isSimpleExpression:` decides which arguments are simple.

## Implementation Notes

- The `numberOfArgumentsForMultiLine` setting is ignored: the limit is part of this layout.
- `isNestedMessage:` looks at the parents of the node and not at `isInCascadeNode`, which stays true inside the arguments of a cascaded message, including the statements of a block.
"
Class {
	#name : 'EFMinimalSpaceFormatter',
	#superclass : 'EFFormatter',
	#category : 'EnlumineurFormatter-Core',
	#package : 'EnlumineurFormatter',
	#tag : 'Core'
}

{ #category : 'examples' }
EFMinimalSpaceFormatter class >> exampleKeywordMessages [
	"Show statements, a nested message, a cascade and assertions once formatted."

	<example>
	(self instanceDefault format: (OCParser parseMethod: 'example
	self foo: (a at: 1 put: 2) bar: 3.
	total := (items inject: 0 into: [ :sum :each | self log: each. sum + each price ]) + tax.
	dictionary at: 1 put: 2; at: 2 put: 3; yourself.
	self assert: (response headers at: #location) equals: url.
	self assert: (a at: 1) + 2 equals: 3.
	^ a copyFrom: 1 to: 5')) inspect
]

{ #category : 'instances' }
EFMinimalSpaceFormatter class >> instanceDefault [

	<sampleInstance>
	^ self new
]

{ #category : 'accessing' }
EFMinimalSpaceFormatter >> compactMessages [
	"The selectors of the messages that stay on one line when they are short and their arguments are simple."

	^ #( #assert:equals: )
]

{ #category : 'testing' }
EFMinimalSpaceFormatter >> fitsCompactLine: aMessageNode [
	"The width is the one of the message alone on its line, so that it does not depend on what is already written on the current line."

	| receiver message |
	receiver := self formattedSourceFor: aMessageNode receiver.
	message := self formatMessageNode: aMessageNode.
	((receiver includesAny: CharacterSet crlf) or: [ message includesAny: CharacterSet crlf ]) ifTrue: [ ^ false ].
	^ self lineIndent * self tabWidth + receiver size + 1 + message size <= self maxCompactLineLength
]

{ #category : 'private - formatting' }
EFMinimalSpaceFormatter >> formatCascadedMessage: aMessageNode [
	"The keywords after the first one get an extra tab, so that they do not look like other messages of the cascade."

	| isMultiLine |
	isMultiLine := self isMultiLineMessage: aMessageNode.
	self formatCommentsFor: aMessageNode.
	self
		indent: (isMultiLine ifTrue: [ 1 ] ifFalse: [ 0 ])
		around: [
			self
				formatSelectorAndArguments: aMessageNode
				firstSeparator: [  ]
				restSeparator: (isMultiLine
					ifTrue: [ [ self newLine ] ]
					ifFalse: [ [ self space ] ]) ]
]

{ #category : 'private - formatting' }
EFMinimalSpaceFormatter >> formatSelectorAndArguments: aMessageNode [
	"A binary message that continues on a new line gets one tab, so that the line does not look like a new statement."

	(aMessageNode isBinary and: [ self isMultiLineMessage: aMessageNode ]) ifFalse: [ ^ super formatSelectorAndArguments: aMessageNode ].
	self indentAround: [ super formatSelectorAndArguments: aMessageNode ]
]

{ #category : 'testing' }
EFMinimalSpaceFormatter >> hasFixedLayout: aMessageNode [
	"Answer whether the settings impose the layout of aMessageNode."

	| selector |
	selector := aMessageNode selector asString.
	^ (self multiLineMessages includes: selector) or: [ self oneLineMessages includes: selector ]
]

{ #category : 'private' }
EFMinimalSpaceFormatter >> indentExtraSpaces: anInteger around: aBlock [
	"Lines are indented with tabs only, never aligned with spaces."

	^ aBlock value
]

{ #category : 'testing' }
EFMinimalSpaceFormatter >> isCompactMessage: aMessageNode [
	"Answer whether aMessageNode stays on one line although it has several arguments."

	^ (self compactMessages includes: aMessageNode selector) and: [
		  (aMessageNode arguments allSatisfy: [ :each | self isSimpleExpression: each ]) and: [ self fitsCompactLine: aMessageNode ] ]
]

{ #category : 'private' }
EFMinimalSpaceFormatter >> isMultiLineMessage: aMessageNode [
	"A nested message is either entirely on one line or has one keyword per line."

	(aMessageNode arguments size < self numberOfArgumentsForMultiLine or: [ self hasFixedLayout: aMessageNode ])
		ifTrue: [ ^ super isMultiLineMessage: aMessageNode ].
	(self isCompactMessage: aMessageNode) ifTrue: [ ^ false ].
	(self isNestedMessage: aMessageNode) ifFalse: [ ^ true ].
	^ (aMessageNode arguments anySatisfy: [ :each | self willBeMultiline: each ]) or: [
		  self isLineTooLongWithString: (self formatMessageNode: aMessageNode) ]
]

{ #category : 'testing' }
EFMinimalSpaceFormatter >> isNestedMessage: aMessageNode [
	"Answer whether aMessageNode is a part of another expression. A statement is not, even when its value is returned or assigned."

	| parent |
	parent := aMessageNode parent.
	[ parent isNotNil and: [ parent isReturn or: [ parent isAssignment ] ] ] whileTrue: [ parent := parent parent ].
	^ parent isNotNil and: [ parent isSequence not ]
]

{ #category : 'testing' }
EFMinimalSpaceFormatter >> isSimpleExpression: aNode [
	"Answer whether aNode is easy to read inside a line: it has at most one binary message or keyword message of one argument, and only unary messages around it."

	(self isUnaryExpression: aNode) ifTrue: [ ^ true ].
	aNode isMessage ifFalse: [ ^ false ].
	aNode isUnary ifTrue: [ ^ self isSimpleExpression: aNode receiver ].
	^ aNode arguments size = 1 and: [ (self isUnaryExpression: aNode receiver) and: [ self isUnaryExpression: aNode arguments first ] ]
]

{ #category : 'testing' }
EFMinimalSpaceFormatter >> isUnaryExpression: aNode [
	"Answer whether aNode is a variable or a literal, possibly followed by unary messages."

	(aNode isVariable or: [ aNode isLiteralNode ]) ifTrue: [ ^ true ].
	^ aNode isMessage and: [ aNode isUnary and: [ self isUnaryExpression: aNode receiver ] ]
]

{ #category : 'accessing' }
EFMinimalSpaceFormatter >> maxCompactLineLength [
	"The width in columns, indentation included, within which a compact message stays on one line."

	^ 80
]

{ #category : 'accessing' }
EFMinimalSpaceFormatter >> numberOfArgumentsForMultiLine [
	"The limit is part of this layout: it does not come from the settings."

	^ 2
]

{ #category : 'accessing' }
EFMinimalSpaceFormatter >> tabWidth [
	"The number of columns of a tab when the width of a line is computed."

	^ 4
]

{ #category : 'visiting' }
EFMinimalSpaceFormatter >> visitArrayNode: anArrayNode [
	"The lines after the first one get one tab, so that they do not look like new statements."

	self indentAround: [ super visitArrayNode: anArrayNode ]
]

{ #category : 'visiting' }
EFMinimalSpaceFormatter >> visitCascadeNode: aCascadeNode [

	self isInCascadeNode: true.
	self visitNode: aCascadeNode receiver.
	self indentAround: [
		self newLineBeforeFirstCascade
			ifTrue: [ self newLine ]
			ifFalse: [ self space ].
		aCascadeNode messages
			do: [ :each | self formatCascadedMessage: each ]
			separatedBy: [
				codeStream nextPut: $;.
				self newLineAfterCascade
					ifTrue: [ self newLine ]
					ifFalse: [ self space ] ] ].
	self isInCascadeNode: false
]

{ #category : 'visiting' }
EFMinimalSpaceFormatter >> visitLiteralArrayNode: aLiteralArrayNode [
	"The lines after the first one get one tab, so that they do not look like new statements."

	self indentAround: [ super visitLiteralArrayNode: aLiteralArrayNode ]
]
