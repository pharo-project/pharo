"
I test that a ComplexBorderStyle draws on a canvas.
"
Class {
	#name : 'ComplexBorderStyleTest',
	#superclass : 'TestCase',
	#category : 'Morphic-Tests-Basic',
	#package : 'Morphic-Tests',
	#tag : 'Basic'
}

{ #category : 'tests' }
ComplexBorderStyleTest >> testDrawWithComplexBorder [

	| polygon canvas |
	polygon := PolygonMorph
		           vertices: {
			           (20 @ 20).
			           (100 @ 20).
			           (60 @ 100) }
		           color: Color yellow
		           borderWidth: 8
		           borderColor: Color black.
	polygon borderStyle: (BorderStyle complexRaised
		 width: 8;
		 baseColor: Color gray;
		 yourself).
	canvas := FormCanvas extent: 120 @ 120 depth: 32.
	canvas fillColor: Color white.
	polygon drawOn: canvas.

	"The border covers the top edge, the inside keeps the fill, the outside stays untouched.
	The engine rounds the fill color, so it is not exactly yellow."
	self assert: ((canvas form colorAt: 60 @ 20) diff: Color yellow) > 0.1.
	self deny: (canvas form colorAt: 60 @ 20) equals: Color white.
	self assert: ((canvas form colorAt: 60 @ 50) diff: Color yellow) < 0.01.
	self assert: (canvas form colorAt: 10 @ 100) equals: Color white
]

{ #category : 'tests' }
ComplexBorderStyleTest >> testFramePolygonWithComplexBorder [

	| canvas |
	canvas := FormCanvas extent: 120 @ 120 depth: 32.
	canvas fillColor: Color white.
	(BorderStyle complexRaised
		 width: 8;
		 baseColor: Color gray;
		 yourself)
		framePolygon: {
			(20 @ 20).
			(100 @ 20).
			(60 @ 100) }
		on: canvas.

	"all three sides are drawn"
	{
		(60 @ 20).
		(80 @ 60).
		(40 @ 60) } do: [ :point | self deny: (canvas form colorAt: point) equals: Color white ].
	self assert: (canvas form colorAt: 60 @ 50) equals: Color white
]
