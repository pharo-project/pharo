"
I describe how a row of a browser looks, without drawing it: the icon in front of its name, the icons after it, and the style and colour of the name. Decorators fill me, and each UI (the Morphic table, a Spec pane) draws me.

When several decorators set the icon in front or the colour, the last one wins; the icons after the name and the styles add up. The colour is a meaning, such as `#problem`, because each UI and theme picks its own colour for it: `#normal`, `#computed`, `#extension`, `#problem` or `#secondary`.
"
Class {
	#name : 'ClyRowDecoration',
	#superclass : 'Object',
	#instVars : [
		'extraIconNames',
		'isBold',
		'isStruckOut',
		'isSmaller',
		'colorMeaning',
		'definitionIconName'
	],
	#category : 'Calypso-NavigationModel-Model',
	#package : 'Calypso-NavigationModel',
	#tag : 'Model'
}

{ #category : 'accessing' }
ClyRowDecoration class >> colorMeanings [
	"Each UI picks the colour of these meanings"

	^ #( #normal #computed #extension #problem #secondary )
]

{ #category : 'decorating' }
ClyRowDecoration >> addExtraIcon: iconName [

	extraIconNames add: iconName
]

{ #category : 'decorating' }
ClyRowDecoration >> beBold [

	isBold := true
]

{ #category : 'decorating' }
ClyRowDecoration >> beSmaller [

	isSmaller := true
]

{ #category : 'decorating' }
ClyRowDecoration >> beStruckOut [

	isStruckOut := true
]

{ #category : 'accessing' }
ClyRowDecoration >> colorMeaning [

	^ colorMeaning
]

{ #category : 'decorating' }
ClyRowDecoration >> colorMeaning: aMeaning [
	"aMeaning is one of the colorMeanings of my class"

	(self class colorMeanings includes: aMeaning) ifFalse: [ NotFound signalFor: aMeaning in: self class colorMeanings ].
	colorMeaning := aMeaning
]

{ #category : 'decorating' }
ClyRowDecoration >> definitionIcon: iconName [
	"A new icon replaces the old one"

	definitionIconName := iconName
]

{ #category : 'accessing' }
ClyRowDecoration >> definitionIconName [

	^ definitionIconName
]

{ #category : 'accessing' }
ClyRowDecoration >> extraIconNames [

	^ extraIconNames
]

{ #category : 'accessing' }
ClyRowDecoration >> hasDefinitionIcon [

	^ definitionIconName ~= self noIconName
]

{ #category : 'initialization' }
ClyRowDecoration >> initialize [

	super initialize.
	definitionIconName := self noIconName.
	extraIconNames := OrderedCollection new.
	isBold := false.
	isStruckOut := false.
	isSmaller := false.
	colorMeaning := #normal
]

{ #category : 'accessing' }
ClyRowDecoration >> isBold [

	^ isBold
]

{ #category : 'accessing' }
ClyRowDecoration >> isSmaller [

	^ isSmaller
]

{ #category : 'accessing' }
ClyRowDecoration >> isStruckOut [

	^ isStruckOut
]

{ #category : 'private' }
ClyRowDecoration >> noIconName [
	"Means that there is no icon"

	^ #noIcon
]
