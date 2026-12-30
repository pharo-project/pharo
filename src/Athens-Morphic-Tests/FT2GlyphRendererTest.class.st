"
Tests for FT2GlyphRenderer guards, including bitmap fonts whose unitsPerEm is zero.
"
Class {
	#name : 'FT2GlyphRendererTest',
	#superclass : 'TestCase',
	#category : 'Athens-Morphic-Tests',
	#package : 'Athens-Morphic-Tests'
}

{ #category : 'tests' }
FT2GlyphRendererTest >> testLoadSurfaceTransformHandlesZeroUnitsPerEmBitmapFont [
	| renderer surfaceClass rendererForm |
	surfaceClass := Object newAnonymousSubclass.
	surfaceClass compile: 'pathTransform ^ AthensAffineTransform new'.

	renderer := FT2GlyphRenderer basicNew.
	renderer instVarNamed: #font put: (Object newAnonymousSubclass
		compile: 'face ^ (Object newAnonymousSubclass
			compile: ''setPixelWidth: w height: h ^ self'';
			compile: ''unitsPerEm ^ 0'';
			compile: ''bbox ^ 0 @ -4 corner: 8 @ 12'';
			yourself) new';
		yourself) new.
	renderer instVarNamed: #pixelSize put: 12.
	renderer instVarNamed: #surface put: surfaceClass new.
	renderer instVarNamed: #blt put: BitBlt new.

	self shouldnt: [ renderer loadSurfaceTransform ] raise: ZeroDivide.
	rendererForm := renderer instVarNamed: #form.
	self assert: rendererForm width > 0.
	self assert: rendererForm height > 0
]
