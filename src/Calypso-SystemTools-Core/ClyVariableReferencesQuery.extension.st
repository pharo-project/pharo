Extension { #name : 'ClyVariableReferencesQuery' }

{ #category : '*Calypso-SystemTools-Core' }
ClyVariableReferencesQuery >> decorateResultMethodEditor: aMethodEditor [
	| vars |
	vars := variableQuery executeForItems.
	aMethodEditor selectAnyVariable: (vars collect: [:each | each name])
]
