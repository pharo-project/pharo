"
I check that LazyListMorph renders row separators on an Athens canvas.
"
Class {
	#name : 'LazyListMorphAthensTest',
	#superclass : 'TestCase',
	#category : 'Athens-Morphic-Tests',
	#package : 'Athens-Morphic-Tests'
}

{ #category : 'tests' }
LazyListMorphAthensTest >> testDrawOnAthensCanvasWithSeparator [

	| listMorph surface |
	listMorph := PluggableListMorph
		on: #( 'one' 'two' 'three' )
		list: #yourself
		selected: nil
		changeSelected: nil
		menu: nil
		keystroke: nil.
	listMorph
		separatorBlockOrSelector: [ :item :index | index = 1 ];
		extent: 200 @ 100.
	listMorph listMorph listChanged.

	surface := AthensCairoSurface extent: 200 @ 100.
	surface drawDuring: [ :canvas |
		self shouldnt: [ listMorph listMorph drawOnAthensCanvas: canvas ] raise: MessageNotUnderstood ]
]
