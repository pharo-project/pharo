"
I am a FreeTypeFont for FreeTypeFontTest. I record whether the font cache already held me when I got my face.
"
Class {
	#name : 'FreeTypeTestFont',
	#superclass : 'FreeTypeFont',
	#instVars : [
		'cachedBeforeItsFace'
	],
	#category : 'FreeType-Tests-Fonts',
	#package : 'FreeType-Tests',
	#tag : 'Fonts'
}

{ #category : 'accessing' }
FreeTypeTestFont >> cachedBeforeItsFace [

	^ cachedBeforeItsFace
]

{ #category : 'accessing' }
FreeTypeTestFont >> setFace: aFreetypeFace pointSize: anInteger [

	cachedBeforeItsFace := self class all includes: self.
	super setFace: aFreetypeFace pointSize: anInteger
]
