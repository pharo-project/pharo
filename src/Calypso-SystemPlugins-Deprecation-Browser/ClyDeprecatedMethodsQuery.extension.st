Extension { #name : 'ClyDeprecatedMethodsQuery' }

{ #category : '*Calypso-SystemPlugins-Deprecation-Browser' }
ClyDeprecatedMethodsQuery >> decorateMethodGroupTableCell: aRowDecoration of: groupItem [
	super decorateMethodGroupTableCell: aRowDecoration of: groupItem.

	aRowDecoration beStruckOut
]
