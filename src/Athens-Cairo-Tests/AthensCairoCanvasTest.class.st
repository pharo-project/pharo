Class {
	#name : 'AthensCairoCanvasTest',
	#superclass : 'TestCase',
	#category : 'Athens-Cairo-Tests-Library',
	#package : 'Athens-Cairo-Tests',
	#tag : 'Library'
}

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
