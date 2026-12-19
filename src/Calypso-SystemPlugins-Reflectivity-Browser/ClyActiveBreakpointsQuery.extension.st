Extension { #name : 'ClyActiveBreakpointsQuery' }

{ #category : '*Calypso-SystemPlugins-Reflectivity-Browser' }
ClyActiveBreakpointsQuery >> decorateMethodGroupTableCell: aRowDecoration of: groupItem [
	super decorateMethodGroupTableCell: aRowDecoration of: groupItem.

	aRowDecoration colorMeaning: #problem.
	aRowDecoration definitionIcon: #smallDebug
]

{ #category : '*Calypso-SystemPlugins-Reflectivity-Browser' }
ClyActiveBreakpointsQuery >> decorateResultMethodEditor: aMethodEditor [

	aMethodEditor selectAnySelector: #(halt halt: haltIf: haltOnce haltOnCount)
]
