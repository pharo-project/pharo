"
Examples rendering text and displaying the result in a Morphic window.
"
Class {
	#name : 'AthensTextRenderWindowExamples',
	#superclass : 'AthensTextRenderExamples',
	#category : 'Athens-Examples-Morphic',
	#package : 'Athens-Examples',
	#tag : 'Morphic'
}

{ #category : 'tests' }
AthensTextRenderWindowExamples class >> testTextWindow [
	<example>

	^ (RubScrolledTextMorph new
		setText: self testText;
		yourself) openInWindowLabeled: 'A fancy looking title text'
]

{ #category : 'tests' }
AthensTextRenderWindowExamples class >> testWindowRender [
	<example>

	| surf win |
	win := self testTextWindow.
	surf := self surfaceClass extent: win extent.
	win position: 0@0.

	surf drawDuring: [ :canvas |
		canvas pathTransform scaleBy: 1.
		canvas fullDrawMorph: win.
	].

	surf asMorph openInWindow
]
