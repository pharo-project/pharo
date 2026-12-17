Extension { #name : 'ClyMethodGroup' }

{ #category : '*Calypso-Browser' }
ClyMethodGroup >> decorateTableCell: aRowDecoration of: groupItem [
	super decorateTableCell: aRowDecoration of: groupItem.

	methodQuery decorateMethodGroupTableCell: aRowDecoration of: groupItem
]
