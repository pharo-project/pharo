Class {
	#name : 'RubMoveEndAction',
	#superclass : 'RubCursorAction',
	#category : 'Morphic-Widgets-Editing-Core',
	#package : 'Morphic-Widgets',
	#tag : 'Editing-Core'
}

{ #category : 'movement' }
RubMoveEndAction >> endOfBuffer: editor [

	^ editor string size + 1
]

{ #category : 'movement' }
RubMoveEndAction >> endOfLine: position editor: editor [

	| string |

	string := editor string.
	^ string indexOfAnyOf: CharacterSet crlf startingAt: position ifAbsent: [ string size + 1 ]
]

{ #category : 'movement' }
RubMoveEndAction >> isForward [
	
	^ true
]

{ #category : 'movement' }
RubMoveEndAction >> moveFromPosition: position inEditor: editor [

	editor invalidateVirtualColumn.
	^ cmdPressed
		  ifTrue: [ self endOfBuffer: editor ]
		  ifFalse: [ self endOfLine: position editor: editor ]
]
