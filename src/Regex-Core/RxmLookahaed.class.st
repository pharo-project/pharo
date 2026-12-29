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
RxmLookahaed >> initialize [
	super initialize.
	positive := true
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
	"Match if the lookahead matches here, or if it does not when I am negative,
	and if the next link then matches from the same position."

	| original start end result |
	original := aMatcher currentState.
	start := aMatcher position.
	result := lookahead matchAgainst: aMatcher.
	aMatcher restoreState: original.
	(result = positive and: [ next matchAgainst: aMatcher ]) ifFalse: [ ^ false ].
	positive ifFalse: [ ^ true ].

	"The groups of a positive lookahead keep what they matched. Markers are added from the end of the match
	to its start, so match the lookahead again now that the next links have added theirs."
	end := aMatcher position.
	aMatcher position: start.
	lookahead matchAgainst: aMatcher.
	aMatcher position: end.
	^ true
]

{ #category : 'accessing' }
RxmLookahaed >> positive: aBoolean [
	positive := aBoolean
]

{ #category : 'building' }
RxmLookahaed >> terminateWith: aNode [
	lookahead terminateWith: aNode.
	super terminateWith: aNode
]
