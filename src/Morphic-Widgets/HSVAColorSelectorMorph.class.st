"
Colour selector featuring a saturation/volume area, hue selection strip and alpha selection strip.
"
Class {
	#name : 'HSVAColorSelectorMorph',
	#superclass : 'Morph',
	#traits : 'TMorphicWidget',
	#classTraits : 'TMorphicWidget classTrait',
	#instVars : [
		'hsvMorph',
		'aMorph',
		'colorSelectedAction'
	],
	#category : 'Morphic-Widgets-Color Picker',
	#package : 'Morphic-Widgets',
	#tag : 'Color Picker'
}

{ #category : 'accessing' }
HSVAColorSelectorMorph >> aMorph [
	"Answer the value of aMorph"

	^ aMorph
]

{ #category : 'accessing' }
HSVAColorSelectorMorph >> aMorph: anObject [
	"Set the value of aMorph"

	aMorph := anObject
]

{ #category : 'accessing' }
HSVAColorSelectorMorph >> alphaSelected: aFloat [
	"The alpha has changed."

	self triggerSelectedColor
]

{ #category : 'accessing' }
HSVAColorSelectorMorph >> colorSelected: aColor [
	"A color has been selected. Set the base color for the alpha channel."

	self aMorph color: aColor.
	self triggerSelectedColor
]

{ #category : 'accessing - defaults' }
HSVAColorSelectorMorph >> defaultColor [
	"Answer the default color/fill style for the receiver."

	^Color transparent
]

{ #category : 'accessing' }
HSVAColorSelectorMorph >> hsvMorph [
	"Answer the value of hsvMorph"

	^ hsvMorph
]

{ #category : 'accessing' }
HSVAColorSelectorMorph >> hsvMorph: anObject [
	"Set the value of hsvMorph"

	hsvMorph := anObject
]

{ #category : 'initialization' }
HSVAColorSelectorMorph >> initialize [
	"Initialize the receiver."

	colorSelectedAction := [ :aColor |  ].
	super initialize.
	self
		extent: 180 @ 168;
		changeTableLayout;
		cellInset: 4;
		aMorph: self newAColorMorph;
		hsvMorph: self newHSVColorMorph;
		addMorphBack: self hsvMorph;
		addMorphBack: self aMorph.
	self aMorph color: self hsvMorph selectedColor
]

{ #category : 'operations' }
HSVAColorSelectorMorph >> newAColorMorph [
	"Answer a new alpha color morph."

	^AColorSelectorMorph new
		model: self;
		hResizing: #spaceFill;
		vResizing: #rigid;
		setValueSelector: #alphaSelected:;
		extent: 24@24
]

{ #category : 'operations' }
HSVAColorSelectorMorph >> newHSVColorMorph [
	"Answer a new hue/saturation/volume color morph."

	^ HSVColorSelectorMorph new
		  hResizing: #spaceFill;
		  vResizing: #spaceFill;
		  whenColorSelectedDo: [ :aColor | self colorSelected: aColor ];
		  yourself
]

{ #category : 'operations' }
HSVAColorSelectorMorph >> selectedColor [
	"Answer the selected color."

	^self hsvMorph selectedColor alpha: self aMorph value
]

{ #category : 'operations' }
HSVAColorSelectorMorph >> selectedColor: aColor [
	"Set the hue and sv components."

	self aMorph value: aColor alpha.
	self hsvMorph selectedColor: aColor beOpaque
]

{ #category : 'operations' }
HSVAColorSelectorMorph >> triggerSelectedColor [
	"Tell the selected colour"

	colorSelectedAction value: self selectedColor
]

{ #category : 'accessing' }
HSVAColorSelectorMorph >> whenColorSelectedDo: aBlock [
	"aBlock receives each color selected, with its alpha"

	colorSelectedAction := aBlock
]
