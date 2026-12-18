Extension { #name : 'ClyAllExtensionMethodsQuery' }

{ #category : '*Calypso-SystemTools-Core' }
ClyAllExtensionMethodsQuery >> decorateMethodGroupTableCell: aRowDecoration of: groupItem [
	super decorateMethodGroupTableCell: aRowDecoration of: groupItem.

	aRowDecoration definitionIcon: #protocolExtension
]
