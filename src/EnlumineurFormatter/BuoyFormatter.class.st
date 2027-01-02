"
I'm a code formatter implementing the ba-st conventions
"
Class {
	#name : 'BuoyFormatter',
	#superclass : 'EFFormatter',
	#category : 'EnlumineurFormatter',
	#package : 'EnlumineurFormatter'
}

{ #category : 'private - formatting' }
BuoyFormatter >> formatArray: anArrayNode [

  codeStream nextPutAll: self spacesInsideArray.
  self indentAround: [ self formatArrayBody: anArrayNode ].
  codeStream nextPutAll: self spacesInsideArray
]

{ #category : 'private - formatting' }
BuoyFormatter >> formatArrayBody: aSequenceNode [

  | statements |
  statements := aSequenceNode statements.
  statements isEmpty ifTrue: [ ^ self ].
  statements doWithIndex: [ :statement :index |
      index > 1 ifTrue: [
          codeStream
            nextPutAll: self spacesBeforeDotInDynamicArray;
            nextPut: $..
          ( self isLineTooLongWithNode: statement )
            ifTrue: [ self newLine ]
            ifFalse: [ self space ]
        ].
      self visitNode: statement.
      self formatStatementCommentsFor: statement
    ]
]

{ #category : 'private - formatting' }
BuoyFormatter >> formatBlock: aBlockNode [

  | isMultiline isBodyTooLong |
  isMultiline := self isMultilineBlock: aBlockNode.

  codeStream nextPutAll: self spacesInsideBlocksString.

  self indent: ( isMultiline ifTrue: [ 1 ] ifFalse: [ 0 ] ) around: [
      self formatBlockArgumentsFor: aBlockNode.
      self formatBlockCommentFor: aBlockNode.

      isBodyTooLong := self isLineTooLongWithNode: aBlockNode body.

      ( isMultiline or: [ isBodyTooLong ] )
        ifTrue: [
            self indent: ( isMultiline ifTrue: [ 0 ] ifFalse: [ 1 ] ) around: [
                ( self shouldPassNewLineAfterHeadOfBlock: aBlockNode ) ifTrue: [ self newLine ].
                self visitSequenceNode: aBlockNode body
              ]
          ]
        ifFalse: [ self visitSequenceNode: aBlockNode body ]
    ].

  ( self lineUpBlockBrackets and: [ isMultiline ] )
    ifTrue: [ self newLine ]
    ifFalse: [ codeStream nextPutAll: self spacesInsideBlocksString ]
]

{ #category : 'private' }
BuoyFormatter >> needsParenthesisFor: aNode [

  | parent |
  aNode ifNil: [ ^ false ].
  aNode isValue ifFalse: [ ^ false ].
  aNode isParseError ifTrue: [ ^ aNode hasParentheses ].
  parent := aNode parent ifNil: [ ^ false ].
  ^ parent isDynamicArray
      ifTrue: [ false ]
      ifFalse: [ super needsParenthesisFor: aNode ]
]
