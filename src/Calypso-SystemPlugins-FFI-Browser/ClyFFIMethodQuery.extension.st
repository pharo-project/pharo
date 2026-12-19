Extension { #name : 'ClyFFIMethodQuery' }

{ #category : '*Calypso-SystemPlugins-FFI-Browser' }
ClyFFIMethodQuery >> decorateMethodGroupTableCell: aRowDecoration of: groupItem [
	super decorateMethodGroupTableCell: aRowDecoration of: groupItem.

	aRowDecoration definitionIcon: #recoverLostChanges
]
