Extension { #name : 'ClyVarDefinitionMethodGroup' }

{ #category : '*Calypso-SystemTools-FullBrowser' }
ClyVarDefinitionMethodGroup >> decorateTableCell: aRowDecoration of: groupItem [
	super decorateTableCell: aRowDecoration of: groupItem.

	aRowDecoration beSmaller.
	aRowDecoration colorMeaning: #secondary
]
