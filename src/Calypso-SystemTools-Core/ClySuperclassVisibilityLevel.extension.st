Extension { #name : 'ClySuperclassVisibilityLevel' }

{ #category : '*Calypso-SystemTools-Core' }
ClySuperclassVisibilityLevel >> decorateMethodGroupTableCell: aRowDecoration of: groupItem [
	aRowDecoration definitionCheckbox: (ClyMethodVisibilityCheckbox for: groupItem browser level: self)
]
