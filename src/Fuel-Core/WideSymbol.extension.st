Extension { #name : 'WideSymbol' }

{ #category : '*Fuel-Core' }
WideSymbol >> fuelAccept: aGeneralMapper [

	^ aGeneralMapper visitWideSymbol: self
]
