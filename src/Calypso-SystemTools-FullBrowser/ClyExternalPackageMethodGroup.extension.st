Extension { #name : 'ClyExternalPackageMethodGroup' }

{ #category : '*Calypso-SystemTools-FullBrowser' }
ClyExternalPackageMethodGroup >> decorateTableCell: aRowDecoration of: groupItem [
	super decorateTableCell: aRowDecoration of: groupItem.

	aRowDecoration definitionIcon: #protocolExtension.

	(groupItem browser isPackagePartOfSelection: self package)
		ifTrue: [ aRowDecoration beBold]
		ifFalse: [ aRowDecoration colorMeaning: #extension]
]
