Extension { #name : 'ClyUndeclaredMethodsQuery' }

{ #category : '*Calypso-SystemPlugins-Undeclared-Browser' }
ClyUndeclaredMethodsQuery >> decorateMethodGroupTableCell: aRowDecoration of: groupItem [
	super decorateMethodGroupTableCell: aRowDecoration of: groupItem.

	aRowDecoration colorMeaning: #problem.
	aRowDecoration definitionIcon: #smallDebug
]
