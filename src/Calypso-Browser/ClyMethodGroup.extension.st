Extension { #name : 'ClyMethodGroup' }

{ #category : '*Calypso-Browser' }
ClyMethodGroup >> decorateTableCell: aRowDecoration of: groupItem [
	"For compatibility, decorateMethodGroupTableCell:of: keeps its name, but it now receives a description instead of the cell"
	super decorateTableCell: aRowDecoration of: groupItem.

	methodQuery decorateMethodGroupTableCell: aRowDecoration of: groupItem
]
