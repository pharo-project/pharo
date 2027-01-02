"
SUnit tests for FTRegexFilter matching and resilience to malformed live-typed regular expressions.
"
Class {
	#name : 'FTRegexFilterTest',
	#superclass : 'TestCase',
	#category : 'Morphic-Widgets-FastTable-Tests-Functions',
	#package : 'Morphic-Widgets-FastTable-Tests',
	#tag : 'Functions'
}

{ #category : 'tests' }
FTRegexFilterTest >> testInvalidRegexPatternsDoNotCrashAndAnswerFalse [

	#( '(' '[a-' '*' ':is' 'a{' 'a{3,2}' ':unknownCharacterPredicate:' ) do: [ :badPattern |
		| filter |
		filter := FTRegexFilter pattern: badPattern.
		self deny: (filter matches: 'apple') ].
	self deny: (FTRegexFilter new matches: 'apple').
	self should: [ (FTRegexFilter pattern: 'app') matches: nil ] raise: MessageNotUnderstood
]

{ #category : 'tests' }
FTRegexFilterTest >> testValidRegexMatchesCaseInsensitively [

	| filter |
	filter := FTRegexFilter pattern: '^(app|ban)'.
	self assert: (filter matches: 'Apple').
	self assert: (filter matches: 'banana').
	self deny: (filter matches: 'cherry')
]
