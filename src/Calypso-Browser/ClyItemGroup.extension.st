Extension { #name : 'ClyItemGroup' }

{ #category : '*Calypso-Browser' }
ClyItemGroup >> decorateTableCell: aRowDecoration of: groupItem [

	self isEditableGroup ifFalse: [
		aRowDecoration colorMeaning: #computed]
]
