"
A TickSelectionCheckboxButtonMorph is the button hidden into the TickSelectionCheckboxMorph
"
Class {
	#name : 'TickSelectionCheckboxButtonMorph',
	#superclass : 'CheckboxButtonMorph',
	#instVars : [
		'index'
	],
	#category : 'Morphic-Deprecated',
	#package : 'Morphic-Deprecated'
}

{ #category : 'accessing' }
TickSelectionCheckboxButtonMorph >> index: anIndex [

	index := anIndex
]

{ #category : 'event handling' }
TickSelectionCheckboxButtonMorph >> mouseUp: evt [
	"Handle the transitions."
	| result |
	result := super mouseUp: evt.
	self pressed: index.
	^ result
]

{ #category : 'events' }
TickSelectionCheckboxButtonMorph >> pressed: anIndex [

	self owner pressed: anIndex
]
