Extension { #name : 'ClyFlaggingMethodsQuery' }

{ #category : '*Calypso-SystemPlugins-Flags-Browser' }
ClyFlaggingMethodsQuery >> decorateMethodGroupTableCell: anItemCellMorph of: groupItem [
	super decorateMethodGroupTableCell: anItemCellMorph of: groupItem.

	anItemCellMorph definitionIcon: #flag
]

{ #category : '*Calypso-SystemPlugins-Flags-Browser' }
ClyFlaggingMethodsQuery >> decorateResultMethodEditor: aMethodEditor [

	aMethodEditor selectAnySelector: #(flag:)
]
