"
I test what the groups of a regular expression remember when the matcher tries a branch and then gives it up.

For example, `(a)?(ab)?` first matches the `a` of 'ab' with its first group, and then all of 'ab' with its second group. The longer match wins, so the first group must be empty.
"
Class {
	#name : 'RxBacktrackingTest',
	#superclass : 'TestCase',
	#category : 'Regex-Core-Tests',
	#package : 'Regex-Core-Tests'
}

{ #category : 'tests' }
RxBacktrackingTest >> testBranchGivenUpLeavesNoMarker [

	| matcher |
	matcher := '(a)?(ab)?' asRegex.
	self assert: (matcher matches: 'ab').
	self assertEmpty: (matcher subexpressions: 2).
	self assert: (matcher subexpressions: 3) equals: #( 'ab' ).

	"The first branch wins, and the shorter one is given up"
	matcher := '(ab)?(a)?' asRegex.
	self assert: (matcher matches: 'ab').
	self assert: (matcher subexpressions: 2) equals: #( 'ab' ).
	self assertEmpty: (matcher subexpressions: 3)
]

{ #category : 'tests' }
RxBacktrackingTest >> testLookaroundLeavesNoMarker [
	"Only the last group belongs to the branch that matches"

	| matcher |
	matcher := '((?!(a)b)c)*(a)b' asRegex.
	self assert: (matcher matches: 'ab').
	self assert: (matcher subexpressions: matcher subexpressionCount) equals: #( 'a' ).
	2 to: matcher subexpressionCount - 1 do: [ :index | self assertEmpty: (matcher subexpressions: index) ]
]

{ #category : 'tests' }
RxBacktrackingTest >> testRepeatedNestedGroups [

	| matcher |
	matcher := '((a)(b)?)+' asRegex.
	self assert: (matcher matches: 'aba').
	self assert: (matcher subexpressions: 2) equals: #( 'ab' 'a' ).
	self assert: (matcher subexpressions: 3) equals: #( 'a' 'a' ).
	self assert: (matcher subexpressions: 4) equals: #( 'b' ).

	"The next match of the same matcher starts without markers"
	self assert: (matcher matches: 'a').
	self assert: (matcher subexpressions: 2) equals: #( 'a' ).
	self assert: (matcher subexpressions: 3) equals: #( 'a' ).
	self assertEmpty: (matcher subexpressions: 4)
]
