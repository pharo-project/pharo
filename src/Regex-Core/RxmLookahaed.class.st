"
Instance holds onto a lookead which matches but does not consume anything.

Instance variables:
	predicate		<RxmLink>
"
Class {
	#name : 'RxmLookahaed',
	#superclass : 'RxmLink',
	#instVars : [
		'lookahead',
		'positive'
	],
	#category : 'Regex-Core-Links',
	#package : 'Regex-Core',
	#tag : 'Links'
}

{ #category : 'instance creation' }
RxmLookahaed class >> with: aPiece [

	^self new lookahead: aPiece
]

{ #category : 'initialization' }
RxmLookahaed >> beNegative [

	positive := false
]

{ #category : 'initialization' }
RxmLookahaed >> bePositive [

	positive := true
]

{ #category : 'initialization' }
RxmLookahaed >> initialize [
	super initialize.
	positive := true
]

{ #category : 'testing' }
RxmLookahaed >> isPositive [

	^ positive
]

{ #category : 'accessing' }
RxmLookahaed >> lookahead [
	^ lookahead
]

{ #category : 'accessing' }
RxmLookahaed >> lookahead: anRxmLink [
	lookahead := anRxmLink
]

{ #category : 'matching' }
RxmLookahaed >> matchAgainst: aMatcher [
	"Match without consuming input if the lookahead subexpression matches (when positive) or fails (when negative)."

	| original result |
	original := aMatcher currentState.
	result := lookahead matchAgainst: aMatcher.
	aMatcher restoreState: original.
	^ result = positive
		and: [ next matchAgainst: aMatcher ]
]
