Extension { #name : 'ClyFlaggingMethodsQuery' }

{ #category : '*Calypso-SystemPlugins-Flags-Browser' }
ClyFlaggingMethodsQuery >> decorateMethodGroupTableCell: aRowDecoration of: groupItem [
	super decorateMethodGroupTableCell: aRowDecoration of: groupItem.

	aRowDecoration definitionIcon: #flag
]

{ #category : '*Calypso-SystemPlugins-Flags-Browser' }
ClyFlaggingMethodsQuery >> decorateResultMethodEditor: aMethodEditor [

	aMethodEditor selectAnySelector: #(flag:)
]
