Class {
	#name : 'AthensCairoCanvasTest',
	#superclass : 'TestCase',
	#category : 'Athens-Cairo-Tests-Library',
	#package : 'Athens-Cairo-Tests',
	#tag : 'Library'
}

{ #category : 'tests' }
AthensCairoCanvasTest >> testErrorSurfaceAndZeroWidthFromFormDoNotCrash [
	| zeroSurface validForm converted |
	self should: [ AthensCairoSurface extent: -10 @ -10 ] raise: Error.
	self should: [ AthensCairoSurface extent: 100000 @ 100000 ] raise: Error.

	zeroSurface := AthensCairoSurface fromForm: (Form extent: 0 @ 4 depth: 32).
	self assert: zeroSurface isSuccess.

	validForm := Form extent: 3 @ 2 depth: 32.
	validForm fillColor: Color red.
	converted := AthensCairoSurface fromForm: validForm.
	self assert: converted isSuccess.
	self assert: converted width equals: 3
]

{ #category : 'tests' }
AthensCairoCanvasTest >> testKerningWithMoreGlyphsThanCharactersDoesNotOverflow [
	| renderer glyphs mockFont glyph1 glyph2 glyph3 |
	renderer := CairoFreetypeFontRenderer new.
	mockFont := Object newAnonymousSubclass new.
	mockFont class compile: 'kerningLeft: leftChar right: rightChar ^ 3'.
	renderer instVarNamed: #originalFont put: mockFont.

	glyph1 := Object newAnonymousSubclass new.
	glyph1 class compile: 'x ^ 10'.
	glyph1 class compile: 'x: aValue ^ aValue'.
	glyph2 := glyph1 copy.
	glyph3 := glyph1 copy.
	glyphs := { glyph1. glyph2. glyph3 }.

	self
		shouldnt: [ renderer applyKerningOn: glyphs of: 'AB' from: 1 to: 2 ]
		raise: SubscriptOutOfBounds.
	self assert: (renderer glyphsOf: 'AB' from: 3 to: 2) size equals: 0.
	self assert: (renderer glyphsOf: '' from: 1 to: 0) size equals: 0
]

{ #category : 'tests' }
AthensCairoCanvasTest >> testTextExtentsAnswerValidData [
	"This works almost as a smoke test since the objective is validate image does not
	 crash, but it will try to valid it also answers something reasonable"
	| surface cairoExtents |

	surface := AthensCairoSurface extent: 100@100.
	surface drawDuring: [ :aCanvas |
		cairoExtents := CairoFontExtents new.
		self assert: cairoExtents width equals: 0.
		aCanvas text: 'Test' extents: cairoExtents.
		self deny: cairoExtents width equals: 0	]
]

{ #category : 'tests' }
AthensCairoCanvasTest >> testVisitCubicSegment [
	| path surface |
	path := AthensSimplePathBuilder createPath: [ :builder |
		builder
			absolute;
			moveTo: 10 @ 10;
			curveVia: 30 @ 90 and: 70 @ 90 to: 90 @ 10 ].
	surface := AthensCairoSurface extent: 100 @ 100.
	surface drawDuring: [ :canvas |
		path do: [ :segment | segment visitWith: canvas ].
		self assert: canvas getCurrentPoint equals: 90.0 @ 10.0 ]
]

{ #category : 'tests' }
AthensCairoCanvasTest >> testVisitLineAndCloseSegments [
	| path surface |
	path := AthensSimplePathBuilder createPath: [ :builder |
		builder
			absolute;
			moveTo: 10 @ 10;
			lineTo: 90 @ 10;
			lineTo: 50 @ 90;
			close ].
	surface := AthensCairoSurface extent: 100 @ 100.
	self shouldnt: [ surface drawDuring: [ :canvas | path do: [ :segment | segment visitWith: canvas ] ] ] raise: Error
]

{ #category : 'tests' }
AthensCairoCanvasTest >> testVisitQuadSegment [
	| path surface |
	path := AthensSimplePathBuilder createPath: [ :builder |
		builder
			absolute;
			moveTo: 10 @ 10;
			curveVia: 50 @ 90 to: 90 @ 10 ].
	surface := AthensCairoSurface extent: 100 @ 100.
	surface drawDuring: [ :canvas |
		path next visitWith: canvas.
		self assert: canvas getCurrentPoint equals: 90.0 @ 10.0 ].
	surface drawDuring: [ :canvas |
		path do: [ :segment | segment visitWith: canvas ].
		self assert: canvas getCurrentPoint equals: 90.0 @ 10.0 ]
]
