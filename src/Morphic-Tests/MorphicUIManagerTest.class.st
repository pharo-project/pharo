Class {
	#name : 'MorphicUIManagerTest',
	#superclass : 'TestCase',
	#category : 'Morphic-Tests',
	#package : 'Morphic-Tests'
}

{ #category : 'tests' }
MorphicUIManagerTest >> testShowWaitCursorWhileReturnsBlockValue [

	| result |
	result := MorphicUIManager new showWaitCursorWhile: [ 42 ].
	self assert: result equals: 42
]
