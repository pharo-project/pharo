Class {
	#name : 'FTTableMorphTest',
	#superclass : 'TestCase',
	#instVars : [
		'table'
	],
	#category : 'Morphic-Widgets-FastTable-Tests-Configuration',
	#package : 'Morphic-Widgets-FastTable-Tests',
	#tag : 'Configuration'
}

{ #category : 'running' }
FTTableMorphTest >> setUp [

	super setUp.
	table := FTTableMorph new.
	table extent: 800 @ 600
]

{ #category : 'running' }
FTTableMorphTest >> tearDown [
	table delete.
	super tearDown
]

{ #category : 'tests' }
FTTableMorphTest >> testCanAlternateRowColors [

	| rows oddRows oddColor evenRows evenColor |
	table
		hideColumnHeaders;
		alternateRowsColor: true.
	table dataSource: (FTSimpleDataSource elements: #( 1 2 3 4 5 )).
	"The table builds its rows when it draws"
	table fullDrawOn: (FormCanvas extent: table extent).
	rows := table container submorphs.

	oddRows := rows withIndexSelect: [ :row :index | index odd ].
	oddColor := oddRows first color.
	evenRows := rows withIndexSelect: [ :row :index | index even ].
	evenColor := evenRows first color.

	self assert: (oddRows collect: [ :e | e color ] as: Set) size equals: 1.
	self assert: (evenRows collect: [ :e | e color ] as: Set) size equals: 1.
	self deny: oddColor equals: evenColor
]

{ #category : 'tests' }
FTTableMorphTest >> testLastRowIsFullyVisibleWhenRowsAreNotHomogeneous [

	| canvas lastRow |
	table
		beRowNotHomogeneous;
		hideColumnHeaders;
		rowHeight: 20;
		intercellSpacing: 0 @ 1;
		extent: 300 @ 721;
		dataSource: (FTSimpleDataSource elements: (1 to: 60)).
	canvas := FormCanvas extent: table extent.
	table fullDrawOn: canvas.

	table scrollToIndex: 60.
	table fullDrawOn: canvas.

	lastRow := table container exposedRows at: 60.
	self assert: lastRow height equals: 20
]

{ #category : 'tests' }
FTTableMorphTest >> testDoubleClickNotifiesEventHandler [

	| fired event |
	fired := false.
	table on: #doubleClick send: #value to: [ fired := true ].
	event := MouseButtonEvent new
		setType: #mouseDown
		position: 10 @ 10
		which: MouseButtonEvent redButton
		buttons: MouseButtonEvent redButton
		hand: nil
		stamp: 0.
	table doubleClick: event.
	self assert: fired
]

{ #category : 'tests' }
FTTableMorphTest >> testResizeContainer [

	| expectedRightSide borderWidth widgetWidth widgetHeight |
	widgetWidth := 800.
	widgetHeight := 600.
	self assert: table bounds equals: (0@0 corner: widgetWidth @ widgetHeight).
	self assert: table borderWidth equals: 0.
	expectedRightSide := widgetWidth - table verticalScrollBarWidth.
	self assert: table container bounds equals: (0@0 corner: expectedRightSide @ widgetHeight).

	widgetWidth := 500.
	widgetHeight := 300.
	borderWidth := 10.
	table borderWidth: borderWidth.
	table extent: widgetWidth @ widgetHeight. "Trigger #resizeContainer."
	self assert: table bounds equals: (0@0 corner: widgetWidth @ widgetHeight).
	expectedRightSide := widgetWidth - table verticalScrollBarWidth - borderWidth.
	self assert: table container bounds equals: (borderWidth @ borderWidth corner: expectedRightSide @ (widgetHeight - borderWidth))
]

{ #category : 'tests' }
FTTableMorphTest >> testVisibleRowsDoNotDependOnTheShownRowWhenRowsAreNotHomogeneous [

	| visibleRowsAtTop |
	table
		beRowNotHomogeneous;
		hideColumnHeaders;
		rowHeight: 20;
		intercellSpacing: 0 @ 1;
		extent: 300 @ 721;
		dataSource: (FTSimpleDataSource elements: (1 to: 60)).
	visibleRowsAtTop := table container calculateExactVisibleRows.

	table basicMoveShowIndexTo: 50.

	self assert: table container calculateExactVisibleRows equals: visibleRowsAtTop
]
