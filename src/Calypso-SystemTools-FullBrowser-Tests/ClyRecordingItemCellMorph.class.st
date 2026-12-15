"
I am a main cell that remembers the names of the icons it is given. A real cell turns `#flag` into a picture and forgets the name, so the decorations of a row cannot be checked by name on it.
"
Class {
	#name : 'ClyRecordingItemCellMorph',
	#superclass : 'ClyMainItemCellMorph',
	#instVars : [
		'iconNames'
	],
	#category : 'Calypso-SystemTools-FullBrowser-Tests',
	#package : 'Calypso-SystemTools-FullBrowser-Tests'
}

{ #category : 'accessing' }
ClyRecordingItemCellMorph >> iconFormSetNamed: iconName [

	iconNames add: iconName.
	^ super iconFormSetNamed: iconName
]

{ #category : 'accessing' }
ClyRecordingItemCellMorph >> iconNames [

	^ iconNames
]

{ #category : 'initialization' }
ClyRecordingItemCellMorph >> initialize [

	iconNames := OrderedCollection new.
	super initialize
]
