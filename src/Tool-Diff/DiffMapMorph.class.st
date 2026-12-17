"
A morph to display a map of join mappings
"
Class {
	#name : 'DiffMapMorph',
	#superclass : 'BorderedMorph',
	#traits : 'TMorphicWidget',
	#classTraits : 'TMorphicWidget classTrait',
	#instVars : [
		'mappings',
		'clickAction'
	],
	#category : 'Tool-Diff-Morphs',
	#package : 'Tool-Diff',
	#tag : 'Morphs'
}

{ #category : 'accessing' }
DiffMapMorph >> adoptPaneColor: paneColor [
	"Change our border color too."

	|c|
	super adoptPaneColor: paneColor.
	paneColor ifNil: [^self].
	c := paneColor alphaMixed: 0.1 with: self theme diffMapColor.
	self borderStyle baseColor: paneColor
]

{ #category : 'accessing - defaults' }
DiffMapMorph >> defaultColor [
	"Answer the default color for the receiver."
	^ self theme diffMapColor
]

{ #category : 'drawing' }
DiffMapMorph >> drawOn: aCanvas [
	"Draw the indicators for the mappings."

	|b f|
	b := self innerBounds insetBy: 2.
	super drawOn: aCanvas.
	b height < 1 ifTrue: [^self].
	f := self mappingsHeight.
	f < 1 ifTrue: [^self].
	f := b height / f.
	aCanvas clipBy: self clippingBounds during: [:c |
		self mappings do: [:j |
			j drawMapOn: c in: b scale: f]]
]

{ #category : 'drawing' }
DiffMapMorph >> drawOnAthensCanvas: anAthensCanvas [
	"Draw the indicators for the mappings."

	|b f|
	b := self innerBounds insetBy: 2.
	super drawOnAthensCanvas: anAthensCanvas.
	b height < 1 ifTrue: [^self].
	f := self mappingsHeight.
	f < 1 ifTrue: [^self].
	f := b height / f.
	anAthensCanvas asCanvasWrapper clipBy: self clippingBounds during: [:c |
		self mappings do: [:j |
			j drawMapOn: c in: b scale: f]]
]

{ #category : 'geometry' }
DiffMapMorph >> extent: newExtent [
	"Update the gradient."

	super extent: newExtent.
	(self fillStyle isNotNil and: [self fillStyle isOrientedFill])
		ifTrue: [self fillStyle direction: 0@self height]
]

{ #category : 'accessing' }
DiffMapMorph >> gradientRampForColor: c [
	"Answer the background gradient ramp to use."

	^{0.0->c darker duller. 0.1-> c lighter.
		0.9->c twiceLighter. 1.0->c darker}
]

{ #category : 'event handling' }
DiffMapMorph >> handlesMouseDown: anEvent [
	"Answer true to report mouse down activity."

	^true
]

{ #category : 'initialization' }
DiffMapMorph >> initialize [
	"Initialize the receiver."

	super initialize.
	clickAction := [ :position |  ].
	self mappings: #(  )
]

{ #category : 'accessing' }
DiffMapMorph >> mappings [
	"Answer the value of mappings"

	^ mappings
]

{ #category : 'accessing' }
DiffMapMorph >> mappings: anObject [
	"Set the value of mappings"

	mappings := anObject.
	self changed
]

{ #category : 'private - accessing' }
DiffMapMorph >> mappingsHeight [
	"Answer the maximum y of all the mappings."

	self mappings ifEmpty: [^0].
	^self mappings last dst range last
]

{ #category : 'event handling' }
DiffMapMorph >> mouseDown: event [
	"Trigger a 0..1 range based on location."

	| b |
	b := self innerBounds insetBy: 2.
	clickAction value: ((event cursorPoint y asFloat - b top / b height min: 1) max: 0)
]

{ #category : 'event handling' }
DiffMapMorph >> whenClickedDo: aBlock [
	"aBlock receives where the map was clicked, from 0 (top) to 1 (bottom)"

	clickAction := aBlock
]
