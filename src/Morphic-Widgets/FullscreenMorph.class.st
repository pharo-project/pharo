"
Provides for another morph to occupy the full screen area (less docking bars).
"
Class {
	#name : 'FullscreenMorph',
	#superclass : 'Morph',
	#traits : 'TMorphicWidget',
	#classTraits : 'TMorphicWidget classTrait',
	#category : 'Morphic-Widgets-Windows',
	#package : 'Morphic-Widgets',
	#tag : 'Windows'
}

{ #category : 'accessing' }
FullscreenMorph >> contentMorph [
	"Answer the current content."

	^self submorphs first
]

{ #category : 'initialization' }
FullscreenMorph >> defaultColor [
	"Return the receiver's default color."

	^Color white
]

{ #category : 'change reporting' }
FullscreenMorph >> displayExtentChanged [

	self updateBounds
]

{ #category : 'initialization' }
FullscreenMorph >> initialize [
	"Initialize the receiver."

	super initialize.
	self
		changeProportionalLayout;
		bounds: self currentWorld clearArea;
		beSticky
]

{ #category : 'private - layout' }
FullscreenMorph >> layoutChanged [
	"Don't pass to owner, since the receiver doesn't care! Improves frame rate."

	fullBounds := nil.
	self layoutPolicy ifNotNil:[:l | l flushLayoutCache]
]

{ #category : 'initialization' }
FullscreenMorph >> postOpenInWorld: aWorld [

	(self submorphs isNotEmpty and: [ self submorphs first isSystemWindow ])
		ifTrue: [ self submorphs first openedFullscreen ].
	super postOpenInWorld: aWorld
]

{ #category : 'initialization' }
FullscreenMorph >> preOpenInWorld: aWorld [

	"Do nothing"
]

{ #category : 'accessing' }
FullscreenMorph >> setContentMorph: aMorph [
	"Replace the submorphs with aMorph."

	self removeAllMorphs.
	self
		addMorph: aMorph
		fullFrame: LayoutFrame identity
]

{ #category : 'private - layout' }
FullscreenMorph >> updateBounds [
	"Update the receiver's bounds to fill the world."

	self bounds: self owner clearArea
]
