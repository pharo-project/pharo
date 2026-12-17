Extension { #name : 'ClyUnimplementedMethodsQuery' }

{ #category : '*Calypso-SystemPlugins-InheritanceAnalysis-Browser' }
ClyUnimplementedMethodsQuery >> decorateMethodGroupTableCell: aRowDecoration of: groupItem [
	super decorateMethodGroupTableCell: aRowDecoration of: groupItem.

	aRowDecoration colorMeaning: #problem
]
