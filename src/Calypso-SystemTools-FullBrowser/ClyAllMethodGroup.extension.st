Extension { #name : 'ClyAllMethodGroup' }

{ #category : '*Calypso-SystemTools-FullBrowser' }
ClyAllMethodGroup >> decorateTableCell: aRowDecoration of: groupItem [
	super decorateTableCell: aRowDecoration of: groupItem.

	self isClassSide ifTrue: [
		aRowDecoration beBold]
]
