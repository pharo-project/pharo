"
I check that Rubric's text renders the same with FreeType fonts when several processes draw at once.
"
Class {
	#name : 'RubFreeTypeRenderingTest',
	#superclass : 'TestCase',
	#category : 'FreeType-Tests-Cache',
	#package : 'FreeType-Tests',
	#tag : 'Cache'
}

{ #category : 'tests' }
RubFreeTypeRenderingTest >> testGlyphAccessIsThreadSafe [
	"This test is weak because it depends in the rendering of Morphic and Rubrik"

	"This test breaks 95% of times"

	self timeLimit: 60 seconds.

	10 timesRepeat: [
		| sem text canvases processes error |
		sem := Semaphore new.
		text := String loremIpsum: 25 * 1024.
		FreeTypeCache current removeAll.
		canvases := Array new: 3.
		error := nil.

		processes := (1 to: 3) collect: [ :index |
			             [
			             [
			             [
			             | canvas |
			             canvas := FormCanvas extent: 1000 @ 1000.
			             canvases at: index put: canvas.
			             RubScrolledTextMorph new
				             setText: text;
				             font: StandardFonts codeFont;
				             bounds: (0 @ 0 corner: canvas form extent);
				             fullDrawOn: canvas ]
				             on: Error
				             do: [ :e | error ifNil: [ error := e ] ] ]
				             ensure: [ sem signal ] ] forkAt: 39 ].

		[ 3 timesRepeat: [ sem wait ] ] ensure: [
			processes do: [ :each | each terminate ] ].

		error ifNotNil: [ self fail: error printString ].
		self assert:
			((canvases at: 1) form bits = (canvases at: 2) form bits and: [
				 (canvases at: 2) form bits = (canvases at: 3) form bits ]) ]
]

{ #category : 'tests' }
RubFreeTypeRenderingTest >> testGlyphAccessIsThreadSafeWhenAskingWidth [
	"This test is weak because it depends in the rendering of Morphic and Rubrik"

	"This test breaks 95% of times"

	self timeLimit: 60 seconds.

	10 timesRepeat: [
		| sem text canvases processes error widthAsk |
		sem := Semaphore new.
		text := String loremIpsum: 25 * 1024.
		FreeTypeCache current removeAll.
		canvases := Array new: 3.
		error := nil.

		widthAsk := [
		            [
		            [
		            1 to: text size do: [ :i |
			            StandardFonts codeFont widthOf: (text at: i).
			            i % 50 = 0 ifTrue: [ Processor yield ] ] ]
			            on: Error
			            do: [ :e | error ifNil: [ error := e ] ] ]
			            ensure: [ sem signal ] ] forkAt: 39.

		processes := ((1 to: 3) collect: [ :index |
			              [
			              [
			              [
			              | canvas |
			              canvas := FormCanvas extent: 1000 @ 1000.
			              canvases at: index put: canvas.
			              RubScrolledTextMorph new
				              setText: text;
				              font: StandardFonts codeFont;
				              bounds: (0 @ 0 corner: canvas form extent);
				              fullDrawOn: canvas ]
				              on: Error
				              do: [ :e | error ifNil: [ error := e ] ] ]
				              ensure: [ sem signal ] ] forkAt: 39 ]) copyWith: widthAsk.

		[ 4 timesRepeat: [ sem wait ] ] ensure: [
			processes do: [ :each | each terminate ] ].

		error ifNotNil: [ self fail: error printString ].
		self assert:
			((canvases at: 1) form bits = (canvases at: 2) form bits and: [
				 (canvases at: 2) form bits = (canvases at: 3) form bits ]) ]
]
