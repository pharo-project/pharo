"
I represent the mode to use for editing class comments
"
Class {
	#name : 'RubSmalltalkCommentMode',
	#superclass : 'RubAbstractSmalltalkMode',
	#category : 'Morphic-Widgets-Editing-Code',
	#package : 'Morphic-Widgets',
	#tag : 'Editing-Code'
}

{ #category : 'accessing' }
RubSmalltalkCommentMode class >> label [
	^ 'Smalltalk comment'
]

{ #category : 'menu' }
RubSmalltalkCommentMode class >> menuKeyword [
	^ 'RubSmalltalkCommentMenu'
]

{ #category : 'menu' }
RubSmalltalkCommentMode class >> menuOn: aBuilder [
	"Specify the menu used when writing code. Try it with:
	(PragmaMenuBuilder
		pragmaKeyword: 'RubSmalltalkCommentMenu'
		model: RubEditingArea new) menu popUpInWorld
	"

	<contextMenu>
	<RubSmalltalkCommentMenu>
	RubSmalltalkCodeMode menuOn: aBuilder
]

{ #category : 'helpers' }
RubSmalltalkCommentMode >> formatMethodCode [
	"do nothing for code comments"
]

{ #category : 'testing' }
RubSmalltalkCommentMode >> isCompletionEnabled [
	^ false
]

{ #category : 'parsing' }
RubSmalltalkCommentMode >> parseExpression: aString [

	^ OCParser parseFaultyExpression: aString
]

{ #category : 'parsing' }
RubSmalltalkCommentMode >> parseSource: aString [

	^ OCParser parseFaultyExpression: aString
]
