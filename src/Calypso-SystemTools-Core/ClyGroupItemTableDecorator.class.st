"
I delegate decoration of any group item to the group itself:

	groupItem actualObject decorateTableCell: anItemCellMorph of: groupItem
	
The actualObject is a kind ClyGroup. There are method, class and package groups.

If you introduce new kind of group then to activate this decorator you will need to annotate me with new decoration strategy for new context of this new group
"
Class {
	#name : 'ClyGroupItemTableDecorator',
	#superclass : 'ClyTableDecorator',
	#category : 'Calypso-SystemTools-Core-TableDecorators',
	#package : 'Calypso-SystemTools-Core',
	#tag : 'TableDecorators'
}

{ #category : 'decoration' }
ClyGroupItemTableDecorator class >> decorateMainTableCell: anItemCellMorph of: groupItem [
	"The group fills a description of its row, and the cell draws it"
	super decorateMainTableCell: anItemCellMorph of: groupItem.

	anItemCellMorph showDecoration: (self decorationOf: groupItem)
]

{ #category : 'decoration' }
ClyGroupItemTableDecorator class >> decorateTableCell: anItemCellMorph of: groupItem [
]

{ #category : 'decoration' }
ClyGroupItemTableDecorator class >> decorationOf: groupItem [
	"The groups used to change the cell. Now they fill a description. For compatibility with the projects that extend Calypso, decorateTableCell:of: keeps its name, but it now receives the description instead of the cell"

	| decoration |
	decoration := ClyRowDecoration new.
	groupItem actualObject decorateTableCell: decoration of: groupItem.
	^ decoration
]
