"
I represent main cell in table row. 
I responsible to show expansion icon, current depth indentation when tree structure is specified.
I allow to decorate me with
- definition morph which will be placed before label
	cellMorph definitionMorph: aMorph
	cellMorph definitionIcon: iconName
- extraToolMorphs which will be placed after label
	cellMorph addExtraTool: aMorph
	cellMorph addExtraIcon: iconName
- any kind of properties for my label
	cellMorph label emphasis: TextEmphasis italic emphasisCode.

I implement layout logic in method #build.

My instances are created using:
	ClyMainItemCellMorph on: aDataSourceItem

I provide two identation strategies which you can switch using fullIndentation variable.
In full identation mode children items are shifted together with collapsing button.
Otherwise collapsion button is always in same place but label and icons are shifted.

Internal Representation and Key Implementation Points.

    Instance Variables
	definitionMorph:		<Morph>
	extraToolMorphs:		<OrderedCollection of<Morph>>
	item:		<ClyDataSourceItem>
	itemDepth:		<Integer>
	fullIndentation: <Boolean>
"
Class {
	#name : 'ClyMainItemCellMorph',
	#superclass : 'ClyItemCellMorph',
	#instVars : [
		'item',
		'definitionMorph',
		'extraToolMorphs',
		'itemDepth',
		'fullIndentation'
	],
	#category : 'Calypso-Browser-Table',
	#package : 'Calypso-Browser',
	#tag : 'Table'
}

{ #category : 'instance creation' }
ClyMainItemCellMorph class >> on: aDataSourceItem [
	^self new
		item: aDataSourceItem
]

{ #category : 'accessing' }
ClyMainItemCellMorph >> actualObject [
	^item actualObject
]

{ #category : 'building' }
ClyMainItemCellMorph >> addBarForFullIndentation [

	| mainItemsCount absentItemsCount requiredWidth |
	mainItemsCount := 0.
	absentItemsCount := mainItemsCount - submorphs size.

	requiredWidth := (absentItemsCount * 16 + (self itemDepth * 8)) * self currentWorld displayScaleFactor.
	requiredWidth = 0 ifTrue: [ ^self ].

	self addMorphBack: (self emptyBarWithWidth: requiredWidth)
]

{ #category : 'building' }
ClyMainItemCellMorph >> addBarForLabelIndentation [

	| placeForExpansionRequired mainItemsCount absentItemsCount requiredWidth |
	placeForExpansionRequired := item rootDataSource definesChildren.
	mainItemsCount := placeForExpansionRequired ifTrue: [ 2 ] ifFalse: [ 1 ].
	absentItemsCount := mainItemsCount - submorphs size.

	requiredWidth := (absentItemsCount * 16 + (self itemDepth * 8)) * self currentWorld displayScaleFactor.
	requiredWidth = 0 ifTrue: [ ^self ].

	self addMorphBack: (self emptyBarWithWidth: requiredWidth)
]

{ #category : 'accessing' }
ClyMainItemCellMorph >> addExtraIcon: iconName [

	| icon |
	icon := self iconFormSetNamed: iconName.
	^self addExtraTool: icon asMorph
]

{ #category : 'accessing' }
ClyMainItemCellMorph >> addExtraTool: aMorph [

	extraToolMorphs ifNil: [ extraToolMorphs := OrderedCollection new].
	extraToolMorphs add: aMorph.
	^aMorph
]

{ #category : 'decorating' }
ClyMainItemCellMorph >> beBold [

	label clyAddEmphasis: TextEmphasis bold
]

{ #category : 'decorating' }
ClyMainItemCellMorph >> beFaded [

	label color: (self fadedColorOf: label color)
]

{ #category : 'decorating' }
ClyMainItemCellMorph >> beItalic [

	label clyAddEmphasis: TextEmphasis italic
]

{ #category : 'decorating' }
ClyMainItemCellMorph >> beSmaller [
	| currentFont |
	currentFont := label font.
	label font: (LogicalFont familyName: currentFont familyName pointSize: currentFont pointSize - 1)
]

{ #category : 'decorating' }
ClyMainItemCellMorph >> beStruckOut [

	label clyAddEmphasis: TextEmphasis struckOut
]

{ #category : 'accessing' }
ClyMainItemCellMorph >> browser [
	^item browser
]

{ #category : 'accessing' }
ClyMainItemCellMorph >> browserItem [
	^item browserItem
]

{ #category : 'building' }
ClyMainItemCellMorph >> build [

	fullIndentation
		ifTrue: [ self buildWithFullIndentation ]
		ifFalse: [ self buildWithLabelIndentation  ]
]

{ #category : 'building' }
ClyMainItemCellMorph >> buildWithFullIndentation [

	| expansionButton |
	self addBarForFullIndentation.
	item supportsExpansion ifTrue: [
		expansionButton := self currentExpansionButton.
		self addMorphBack: expansionButton].
	definitionMorph ifNotNil: [
		definitionMorph width: 16 scaledByDisplayScaleFactor.
		 self addMorphBack: definitionMorph].


	self addMorphBack: label.
	extraToolMorphs ifNotNil: [ extraToolMorphs do: [:each |
			each width: 16 scaledByDisplayScaleFactor.
			 self addMorphBack: each  ] ]
]

{ #category : 'building' }
ClyMainItemCellMorph >> buildWithLabelIndentation [

	| expansionButton |
	item supportsExpansion ifTrue: [
		expansionButton := self currentExpansionButton.
		self addMorphBack: expansionButton].
	definitionMorph ifNotNil: [
		definitionMorph width: 16 * self currentWorld displayScaleFactor.
		 self addMorphBack: definitionMorph].

	self addBarForLabelIndentation.
	self addMorphBack: label.
	extraToolMorphs ifNotNil: [ extraToolMorphs do: [:each |
			each width: 16 * self currentWorld displayScaleFactor.
			 self addMorphBack: each  ] ]
]

{ #category : 'decorating' }
ClyMainItemCellMorph >> checkboxMorphOn: aCheckbox [
	"A checkbox without a label, in a transparent morph"

	| checkboxMorph container |
	checkboxMorph := CheckboxMorph on: aCheckbox selected: #isChecked changeSelected: #checked:.
	checkboxMorph
		borderWidth: 0;
		vResizing: #shrinkWrap;
		hResizing: #shrinkWrap.
	checkboxMorph labelMorph delete.
	container := Morph new.
	container
		color: Color transparent;
		changeTableLayout;
		vResizing: #shrinkWrap;
		hResizing: #shrinkWrap;
		minWidth: 0;
		minHeight: 0.
	container addMorph: checkboxMorph.
	^ container
]

{ #category : 'buttons' }
ClyMainItemCellMorph >> collapsedButton [
	^ IconicButtonMorph new
		target: item;
		actionSelector: #expand;
		arguments: {};
		labelFormSet: self theme treeUnexpandedFormSet;
		color: Color transparent;
		helpText: 'Expand Item';
		borderWidth: 0
]

{ #category : 'decorating' }
ClyMainItemCellMorph >> colorOfMeaning: aMeaning [
	"The colours of the Morphic browser. The Spec browser asks its theme instead"

	^ {
		  (#normal -> label color).
		  (#computed -> self theme calypsoFrozenItemColor).
		  (#extension -> self theme classExtensionColor).
		  (#problem -> Color red).
		  (#secondary -> Color gray) } asDictionary at: aMeaning
]

{ #category : 'buttons' }
ClyMainItemCellMorph >> currentExpansionButton [

	item hasChildren ifFalse: [^FTTreeDataSource emptyMorph].

	^item isExpanded
		ifTrue: [ self expandedButton ]
		ifFalse: [self collapsedButton]
]

{ #category : 'accessing' }
ClyMainItemCellMorph >> definitionIcon: iconName [

	| icon |
	icon := self iconFormSetNamed: iconName.
	^self definitionMorph: icon asMorph
]

{ #category : 'accessing' }
ClyMainItemCellMorph >> definitionMorph: aMorph [

	definitionMorph := aMorph.
	definitionMorph width: 16 scaledByDisplayScaleFactor.
	^definitionMorph
]

{ #category : 'building' }
ClyMainItemCellMorph >> emptyBarWithWidth: aNumber [
	| bar |
	bar := Morph new.
	bar
		setNamePropertyTo: 'emptyBar';
		color: Color transparent;
		changeTableLayout;
		vResizing: #spaceFill;
		hResizing: #rigid;
		minWidth: 0;
		width: aNumber.
	^bar
]

{ #category : 'buttons' }
ClyMainItemCellMorph >> expandedButton [
	^ IconicButtonMorph new
		target: item;
		actionSelector: #collapse;
		arguments: {};
		labelFormSet: self theme treeExpandedFormSet;
		color: Color transparent;
		helpText: 'Unexpand Item';
		borderWidth: 0
]

{ #category : 'decorating' }
ClyMainItemCellMorph >> fadedColorOf: aColor [
	"A light colour becomes darker and a dark one lighter, so the name stands out less in any theme"

	^ aColor contrastingColorAdjustment contrastingColorAdjustment
]

{ #category : 'initialization' }
ClyMainItemCellMorph >> initialize [
	super initialize.
	fullIndentation := false.
	self cellInset: (2@0) scaledByDisplayScaleFactor
]

{ #category : 'accessing' }
ClyMainItemCellMorph >> item [
	^ item
]

{ #category : 'accessing' }
ClyMainItemCellMorph >> item: aDataSourceItem [
	item := aDataSourceItem
]

{ #category : 'accessing' }
ClyMainItemCellMorph >> itemDepth [
	^itemDepth ifNil: [item depth]
]

{ #category : 'accessing' }
ClyMainItemCellMorph >> overrideItemDepthByDelta: delta [
	^itemDepth := item depth + delta
]

{ #category : 'decorating' }
ClyMainItemCellMorph >> showDecoration: aRowDecoration [

	self showDefinitionOf: aRowDecoration.
	aRowDecoration extraIconNames do: [ :each | self addExtraIcon: each ].
	aRowDecoration extraCheckboxes do: [ :each | self addExtraTool: (self checkboxMorphOn: each) ].
	self showStyleOf: aRowDecoration.
	aRowDecoration usesFullIndentation ifTrue: [ self useFullIndentation ]
]

{ #category : 'decorating' }
ClyMainItemCellMorph >> showDefinitionOf: aRowDecoration [
	"A checkbox wins over an icon"

	aRowDecoration hasDefinitionCheckbox ifTrue: [
		^ self definitionMorph: (self checkboxMorphOn: aRowDecoration definitionCheckbox) ].
	aRowDecoration hasDefinitionIcon ifTrue: [ self definitionIcon: aRowDecoration definitionIconName ]
]

{ #category : 'decorating' }
ClyMainItemCellMorph >> showStyleOf: aRowDecoration [

	aRowDecoration isBold ifTrue: [ self beBold ].
	aRowDecoration isItalic ifTrue: [ self beItalic ].
	aRowDecoration isStruckOut ifTrue: [ self beStruckOut ].
	aRowDecoration isSmaller ifTrue: [ self beSmaller ].
	label color: (self colorOfMeaning: aRowDecoration colorMeaning).
	"Fading changes the colour of the meaning, so it comes after it"
	aRowDecoration isFaded ifTrue: [ self beFaded ]
]

{ #category : 'accessing' }
ClyMainItemCellMorph >> useFullIndentation [
	fullIndentation := true
]
