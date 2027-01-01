Extension { #name : 'ClyUnclassifiedMethodsQuery' }

{ #category : '*Calypso-SystemTools-Core' }
ClyUnclassifiedMethodsQuery >> decorateMethodGroupTableCell: aRowDecoration of: groupItem [
	super decorateMethodGroupTableCell: aRowDecoration of: groupItem.

	aRowDecoration colorMeaning: #problem
]
