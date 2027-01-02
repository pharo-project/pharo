Class {
	#name : 'RubMoveRightAction',
	#superclass : 'RubCursorAction',
	#category : 'Morphic-Widgets-Editing-Core',
	#package : 'Morphic-Widgets',
	#tag : 'Editing-Core'
}

{ #category : 'movement' }
RubMoveRightAction >> isForward [
	
	^ true.
]

{ #category : 'movement' }
RubMoveRightAction >> moveFromPosition: position inEditor: editor [

	editor invalidateVirtualColumn.
	^ cmdPressed 
		  ifTrue: [ self nextWordPosition: position editor: editor ]
		  ifFalse: [ self nextCharacterPosition: position editor: editor ]
]

{ #category : 'movement' }
RubMoveRightAction >> nextCharacterPosition: position editor: editor [

	| step |
	step := (editor isCRLFAt: position in: editor string)
		        ifTrue: [ 2 ]
		        ifFalse: [ 1 ].
	^ position + step min: editor bufferSize + 1
]

{ #category : 'movement' }
RubMoveRightAction >> nextWordPosition: position editor: editor [

	^ editor nextWord: position stopOnUpperCase: optionPressed 
]
