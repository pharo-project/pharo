"
SUnit tests for FindReplaceService and RubTextEditor regex searching, anchors, zero-width progression, and invalid-regex handling.
"
Class {
	#name : 'RubFindReplaceServiceTest',
	#superclass : 'TestCase',
	#instVars : [
		'area',
		'editor',
		'service'
	],
	#category : 'Rubric-Tests-Editing-Core',
	#package : 'Rubric-Tests',
	#tag : 'Editing-Core'
}

{ #category : 'running' }
RubFindReplaceServiceTest >> setText: aString [

	area updateTextWith: aString.
	editor selectInvisiblyFrom: 1 to: 0.
	service findStartIndex: 1
]

{ #category : 'running' }
RubFindReplaceServiceTest >> setUp [

	super setUp.
	area := RubEditingArea new.
	editor := area editor.
	service := FindReplaceService newFor: area.
	service textArea: area.
	area announcer
		when: RubSelectionChanged
		send: #whenTextAreaSelectionChanged:
		to: service
]

{ #category : 'tests' }
RubFindReplaceServiceTest >> testBackwardsReplaceReplacesSelectedAdjacentMatch [

	self setText: 'foofoofoo'.
	service
		findText: 'foo' isRegex: false;
		replaceText: '_';
		wrapAround: false;
		searchBackwards: true;
		findStartIndex: 10.
	self assert: service find equals: (7 to: 9).
	self assert: service find equals: (4 to: 6).
	service replace.
	self assert: editor string equals: 'foo_foo'.
	self assert: service find equals: (1 to: 3).
	service replace.
	self assert: editor string equals: '__foo'.

	self setText: '"a""b" x'.
	service
		findText: '"[^"]*"' isRegex: true;
		replaceText: '_';
		wrapAround: false;
		searchBackwards: true;
		findStartIndex: 9.
	self assert: service find equals: (4 to: 6).
	self assert: service find equals: (1 to: 3).
	service replace.
	self assert: editor string equals: '_"b" x'.

	self setText: 'aab'.
	service
		findText: 'a' isRegex: false;
		replaceText: '_';
		wrapAround: false;
		searchBackwards: true;
		findStartIndex: 4.
	self assert: service find equals: (2 to: 2).
	self assert: service find equals: (1 to: 1).
	service replace.
	self assert: editor string equals: '_ab'.

	self setText: 'foo foo'.
	editor selectInvisiblyFrom: 5 to: 4.
	service
		findText: 'foo' isRegex: false;
		wrapAround: false;
		searchBackwards: true;
		findStartIndex: nil.
	self assert: service find equals: (1 to: 3)
]

{ #category : 'tests' }
RubFindReplaceServiceTest >> testBackwardsSearchFindsMatchesStartingAtOrBeforeCursor [

	self setText: 'say "hi" and "bye"'.
	service
		findText: '".*"' isRegex: true;
		wrapAround: false;
		searchBackwards: true;
		findStartIndex: 9.
	self assert: service find equals: (5 to: 18).
	self assert: service find isNil.

	service
		findText: '"[^"]*"' isRegex: true;
		wrapAround: false;
		searchBackwards: true;
		findStartIndex: 16.
	self assert: service find equals: (14 to: 18).
	self assert: service find equals: (5 to: 8).
	self assert: service find isNil.

	service
		findText: 'and' isRegex: false;
		wrapAround: false;
		searchBackwards: true;
		findStartIndex: 11.
	self assert: service find equals: (10 to: 12).
	self assert: service find isNil
]

{ #category : 'tests' }
RubFindReplaceServiceTest >> testBackwardsSearchPreservesEndOfLineAndWordAnchors [

	self setText: 'foobar'.
	self assert: (editor findPrevious: 'foo$' asRegex startingAt: 3) isNil.
	self assert: (editor findPrevious: 'foo\>' asRegex startingAt: 3) isNil.

	self setText: 'foo' , String cr , 'bar'.
	self assert: (editor findPrevious: 'foo$' asRegex startingAt: 7) equals: (1 to: 3)
]

{ #category : 'tests' }
RubFindReplaceServiceTest >> testFindRegexReturnsNilOnMalformedPattern [

	self setText: 'Hello World'.
	#( '(unclosed' '[a-' '*' ) do: [ :invalidPattern |
		service findText: invalidPattern isRegex: true.
		self assert: service findRegex isNil.
		self assert: service find isNil.
		self assert: editor string equals: 'Hello World' ]
]

{ #category : 'tests' }
RubFindReplaceServiceTest >> testMidLineSearchPreservesBeginningOfLineAndWordAnchors [

	self setText: 'hello foo' , String cr , 'foo'.
	self assert: (editor findNext: '^foo' asRegex startingAt: 7) equals: (11 to: 13).
	editor replaceAll: '^foo' asRegex with: 'BAR' startingAt: 7.
	self assert: editor string equals: 'hello foo' , String cr , 'BAR'.

	self setText: 'foobar bar'.
	self assert: (editor findNext: '\<bar\>' asRegex startingAt: 4) equals: (8 to: 10)
]

{ #category : 'tests' }
RubFindReplaceServiceTest >> testReplaceAllWithInvalidRegexDoesNotCorruptDocument [

	self setText: 'Hello World'.
	service findText: '(unclosed' isRegex: true.
	service replaceText: 'BOOM'.
	service replaceAll.
	self assert: editor string equals: 'Hello World'.

	editor replaceAll: nil with: 'BOOM'.
	editor replaceAll: nil with: 'BOOM' startingAt: 1.
	self assert: editor string equals: 'Hello World'.

	self setText: 'foo' , String cr , 'bar'.
	service findText: '^' isRegex: true.
	service replaceText: '> '.
	service replaceAll.
	self assert: editor string equals: '> foo' , String cr , '> bar'
]

{ #category : 'tests' }
RubFindReplaceServiceTest >> testZeroWidthRegexFindProgressesAcrossLinesAndWraps [

	self setText: 'foo' , String cr , 'bar'.
	service
		findText: '^' isRegex: true;
		wrapAround: false;
		searchBackwards: false;
		findStartIndex: 1.
	self assert: service find equals: (1 to: 0).
	self assert: service find equals: (5 to: 4).
	self assert: service find isNil.

	service
		wrapAround: true;
		findStartIndex: 1.
	self assert: service find equals: (1 to: 0).
	self assert: service find equals: (5 to: 4).
	self assert: service find equals: (1 to: 0).

	service
		findText: '$' isRegex: true;
		wrapAround: false;
		searchBackwards: false;
		findStartIndex: 1.
	self assert: service find equals: (4 to: 3).
	self assert: service find equals: (8 to: 7).
	self assert: service find isNil.

	service
		findText: '^' isRegex: true;
		wrapAround: false;
		searchBackwards: true;
		findStartIndex: 7.
	self assert: service find equals: (5 to: 4).
	self assert: service find equals: (1 to: 0).
	self assert: service find isNil
]

{ #category : 'tests' }
RubFindReplaceServiceTest >> testZeroWidthRegexReplaceProgressesAcrossMatches [

	self setText: 'foo' , String cr , 'bar'.
	service
		findText: '$' isRegex: true;
		replaceText: '!';
		wrapAround: false;
		searchBackwards: false;
		findStartIndex: 1.
	self assert: service find equals: (4 to: 3).
	service replace.
	self assert: editor string equals: 'foo!' , String cr , 'bar'.
	self assert: service find equals: (9 to: 8).
	service replace.
	self assert: editor string equals: 'foo!' , String cr , 'bar!'.
	self assert: service find isNil.

	self setText: 'foo bar'.
	service
		findText: '\>' isRegex: true;
		replaceText: '_end';
		wrapAround: false;
		searchBackwards: false;
		findStartIndex: 1.
	self assert: service find equals: (4 to: 3).
	service replace.
	self assert: editor string equals: 'foo_end bar'.
	self assert: service find equals: (12 to: 11).
	service replace.
	self assert: editor string equals: 'foo_end bar_end'.
	self assert: service find isNil.

	self setText: 'foo' , String cr , 'bar'.
	service
		findText: '^' isRegex: true;
		replaceText: '> ';
		wrapAround: false;
		searchBackwards: true;
		findStartIndex: 8.
	self assert: service find equals: (5 to: 4).
	service replace.
	self assert: editor string equals: 'foo' , String cr , '> bar'.
	self assert: service find equals: (1 to: 0).
	service replace.
	self assert: editor string equals: '> foo' , String cr , '> bar'.
	self assert: service find isNil
]
