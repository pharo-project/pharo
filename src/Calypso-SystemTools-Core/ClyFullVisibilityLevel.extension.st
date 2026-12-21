Extension { #name : 'ClyFullVisibilityLevel' }

{ #category : '*Calypso-SystemTools-Core' }
ClyFullVisibilityLevel >> decorateMethodGroupTableCell: aRowDecoration of: groupItem [
	aRowDecoration addExtraIcon: #hierarchy.
	aRowDecoration addExtraCheckbox: (ClyMethodVisibilityCheckbox for: groupItem browser level: self)
]
