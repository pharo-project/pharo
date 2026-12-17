"
I contain table rows, but opposite to my parent, I calculate my row heights allowing users to display tables with rows of different height.
"
Class {
	#name : 'FTTableContainerRowNotHomogeneousMorph',
	#superclass : 'FTTableContainerMorph',
	#category : 'Morphic-Widgets-FastTable-Base',
	#package : 'Morphic-Widgets-FastTable',
	#tag : 'Base'
}

{ #category : 'private' }
FTTableContainerRowNotHomogeneousMorph >> calculateExactVisibleRows [
	"Answer the rows to show in list - with possible fraction.
	 When there is still space after the last row, the rows before the first shown one count too:
	 as in my superclass, the answer is what the list can contain, wherever it is scrolled."

	| dataSource spacing firstIndex remainingHeight visibleRows |
	self table hasDataSource ifFalse: [ ^ super calculateExactVisibleRows ].

	dataSource := self table dataSource.
	spacing := self table intercellSpacing y.
	firstIndex := self table showIndex max: 1.
	remainingHeight := self height.
	headerRow ifNotNil: [ remainingHeight := remainingHeight - headerRow height - spacing ].
	visibleRows := 0.
	{ (firstIndex to: dataSource numberOfRows).
	  ((firstIndex - 1 min: dataSource numberOfRows) to: 1 by: -1) } do: [ :indexes |
		indexes do: [ :rowIndex |
			| height |
			height := (dataSource rowHeight: rowIndex) + spacing.
			height > remainingHeight ifTrue: [ ^ visibleRows + (remainingHeight / height max: 0) ].
			remainingHeight := remainingHeight - height.
			visibleRows := visibleRows + 1 ] ].
	^ visibleRows
]

{ #category : 'drawing' }
FTTableContainerRowNotHomogeneousMorph >> rowHeight: rowIndex default: aNumber [

	^ self table dataSource rowHeight: rowIndex
]
