Class {
	#name : 'RubScrolledTextMorphTest',
	#superclass : 'TestCase',
	#instVars : [
		'morph'
	],
	#category : 'Rubric-Tests-Base',
	#package : 'Rubric-Tests',
	#tag : 'Base'
}

{ #category : 'helpers' }
RubScrolledTextMorphTest >> newWorld [
	"A world needs a hand to open a menu"

	| world hand |
	world := WorldMorph new.
	world extent: 800 @ 600.
	hand := HandMorph new.
	world addHand: hand.
	world activeHand: hand.
	^ world
]

{ #category : 'running' }
RubScrolledTextMorphTest >> setUp [
	super setUp.
	morph := RubScrolledTextMorph new.
	morph extent: 400@250.
	morph setTextWith: 'one two three four'
]

{ #category : 'running' }
RubScrolledTextMorphTest >> tearDown [

	morph delete.
	super tearDown
]

{ #category : 'tests' }
RubScrolledTextMorphTest >> testEmbeddedAnchorInTextAreDrawnAtRightPosition [
	| circle longTextWithCircleAtEnd canvas|
	self skip. "Test fail in CI"
	circle := CircleMorphCounter new extent: 50 @ 50;color: Color blue.
	longTextWithCircleAtEnd := ((String loremIpsum: 10000),
		(String value: 1)) asText
			addAttribute: (TextAnchor new anchoredMorph: circle).

	self assert: circle owner isNil.
	self assert: circle position equals: 0@0.
	morph updateTextWith: longTextWithCircleAtEnd.
	canvas := FormCanvas extent: 500@500.
	canvas fullDrawMorph: morph.

	self assert: circle owner equals: nil.
	self assert: circle counter equals: 0.

	morph scrollToEndOfText.
	canvas := FormCanvas extent: 500@500.
	canvas fullDrawMorph: morph.
	self assert: circle counter > 0
]

{ #category : 'tests' }
RubScrolledTextMorphTest >> testGhostText [
	| scrolledText |
	scrolledText := RubScrolledTextMorph new
				ghostText: 'This is a cool ghost text';
				yourself.
	self assert: scrolledText ghostText string equals: 'This is a cool ghost text'
]

{ #category : 'tests' }
RubScrolledTextMorphTest >> testMouseEnterSegmentIconOpensMenuInWorld [
	"The menu runs a render loop on the world it is opened in, until it is closed"

	| world segment displayer menu menuOwner |
	world := self newWorld.
	world addMorph: morph.
	morph withTextSegmentIcons.
	segment := RubUnderlinedSegmentMorph from: 1 to: 4.
	segment
		icon: (Form extent: 16 @ 16 depth: 32);
		iconBlock: [ :aSegment | aSegment ];
		label: 'A message'.
	morph addSegment: segment.
	displayer := morph allMorphs detect: [ :each | each isKindOf: RubTextSegmentIconDisplayer ].
	world defer: [
		menu := world allMorphs detect: [ :each | each isKindOf: RubSegmentIconMenuMorph ].
		menuOwner := menu owner.
		menu delete ].

	world becomeActiveDuring: [ displayer mouseEnter: nil in: { segment } ].

	self assert: menuOwner identicalTo: world.
	self assert: (menu items collect: [ :each | each contents asString ]) asArray equals: #( 'A message' )
]
