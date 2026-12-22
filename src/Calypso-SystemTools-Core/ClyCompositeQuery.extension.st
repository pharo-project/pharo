Extension { #name : 'ClyCompositeQuery' }

{ #category : '*Calypso-SystemTools-Core' }
ClyCompositeQuery >> decorateMethodGroupTableCell: aRowDecoration of: groupItem [
	subqueries do: [:each |
		each decorateMethodGroupTableCell: aRowDecoration of: groupItem  ]
]

{ #category : '*Calypso-SystemTools-Core' }
ClyCompositeQuery >> decorateResultMethodEditor: aMethodEditor [

	subqueries do: [ :each | each decorateResultMethodEditor: aMethodEditor]
]
