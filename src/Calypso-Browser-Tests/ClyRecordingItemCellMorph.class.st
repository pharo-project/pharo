"
I am a main cell that remembers the names of the icons it is given. A real cell turns `#flag` into a picture and forgets the name, so the decorations of a row cannot be checked by name on it.
"
Class {
	#name : 'ClyRecordingItemCellMorph',
	#superclass : 'ClyMainItemCellMorph',
	#instVars : [
		'allIconNames'
	],
	#category : 'Calypso-Browser-Tests',
	#package : 'Calypso-Browser-Tests'
}

{ #category : 'accessing' }
ClyRecordingItemCellMorph >> allIconNames [
	"The icons before and after the name, in the order they were given"

	^ allIconNames
]

{ #category : 'accessing' }
ClyRecordingItemCellMorph >> definitionMorph [

	^ definitionMorph
]

{ #category : 'accessing' }
ClyRecordingItemCellMorph >> extraToolMorphs [

	^ extraToolMorphs
]

{ #category : 'accessing' }
ClyRecordingItemCellMorph >> iconFormSetNamed: iconName [
	"Answer a blank form, because the picture does not matter"

	allIconNames add: iconName.
	^ FormSet form: (Form extent: 16 @ 16)
]

{ #category : 'initialization' }
ClyRecordingItemCellMorph >> initialize [

	allIconNames := OrderedCollection new.
	super initialize
]

{ #category : 'accessing' }
ClyRecordingItemCellMorph >> usesFullIndentation [

	^ fullIndentation
]
