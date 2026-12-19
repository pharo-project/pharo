Extension { #name : 'ClyFailedTestMethodsQuery' }

{ #category : '*Calypso-SystemPlugins-SUnit-Browser' }
ClyFailedTestMethodsQuery >> decorateMethodGroupTableCell: aRowDecoration of: groupItem [
	super decorateMethodGroupTableCell: aRowDecoration of: groupItem.

	"we can detect that yellow color is needed but it looks bad"
	aRowDecoration colorMeaning: #problem
]
