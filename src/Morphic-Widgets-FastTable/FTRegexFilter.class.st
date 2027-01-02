"
I am filter implemented by regex expressions

Internal Representation and Key Implementation Points.

    Instance Variables
	regex:		<RxMatcher>
"
Class {
	#name : 'FTRegexFilter',
	#superclass : 'FTFilter',
	#instVars : [
		'regex'
	],
	#category : 'Morphic-Widgets-FastTable-Functions',
	#package : 'Morphic-Widgets-FastTable',
	#tag : 'Functions'
}

{ #category : 'matching' }
FTRegexFilter >> matches: aString [

	regex ifNil: [ ^ false ].
	^ [ regex search: aString ]
		on: RegexError
		do: [ false ]
]

{ #category : 'accessing' }
FTRegexFilter >> pattern: aString [
	super pattern: aString.

	regex := self patternFromString: aString
]

{ #category : 'accessing' }
FTRegexFilter >> patternFromString: aString [
	" do not throw an error if the pattern is bad - important in case of auto-accepting"

	^ [ aString asRegexIgnoringCase ]
		on: RegexError
		do: [ nil ]
]
