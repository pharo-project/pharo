"
I describe how a row of a browser looks, without drawing it: what is in front of its name (an icon or a checkbox), the icons and checkboxes after it, the style and colour of the name, and the indentation of the row. Decorators fill me, and each UI (the Morphic table, a Spec pane) draws me.

In front of the name there is room for one thing: a new icon replaces the old one, and a checkbox wins over an icon. The icons and checkboxes after the name and the styles add up. A checkbox is any object that answers `isChecked` and `checked:`. The colour is a meaning, such as `#problem`, because each UI and theme picks its own colour for it: see `colorMeanings`.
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
		'definitionIconName',
		'definitionCheckbox',
		'extraCheckboxes',
		'isItalic',
		'isLighter',
		'usesFullIndentation'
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
ClyRowDecoration >> addExtraCheckbox: aCheckbox [

	extraCheckboxes add: aCheckbox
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
ClyRowDecoration >> beItalic [

	isItalic := true
]

{ #category : 'decorating' }
ClyRowDecoration >> beLighter [

	isLighter := true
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

{ #category : 'accessing' }
ClyRowDecoration >> definitionCheckbox [

	^ definitionCheckbox
]

{ #category : 'decorating' }
ClyRowDecoration >> definitionCheckbox: aCheckbox [
	"It wins over an icon"

	definitionCheckbox := aCheckbox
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
ClyRowDecoration >> extraCheckboxes [

	^ extraCheckboxes
]

{ #category : 'accessing' }
ClyRowDecoration >> extraIconNames [

	^ extraIconNames
]

{ #category : 'accessing' }
ClyRowDecoration >> hasDefinitionCheckbox [

	^ definitionCheckbox isNotNil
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
	extraCheckboxes := OrderedCollection new.
	isBold := false.
	isItalic := false.
	isStruckOut := false.
	isLighter := false.
	isSmaller := false.
	usesFullIndentation := false.
	colorMeaning := #normal
]

{ #category : 'accessing' }
ClyRowDecoration >> isBold [

	^ isBold
]

{ #category : 'accessing' }
ClyRowDecoration >> isItalic [

	^ isItalic
]

{ #category : 'accessing' }
ClyRowDecoration >> isLighter [

	^ isLighter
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

{ #category : 'decorating' }
ClyRowDecoration >> useFullIndentation [
	"The row is indented from its left edge, not only its name"

	usesFullIndentation := true
]

{ #category : 'accessing' }
ClyRowDecoration >> usesFullIndentation [

	^ usesFullIndentation
]
