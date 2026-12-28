Extension { #name : 'ClassDescription' }

{ #category : '*Deprecated15-Kernel' }
ClassDescription >> isLocalSelector: aSelector [

	self
		deprecated: 'Use #includesLocalSelector: instead.'
		in: #Pharo15
		transformWith: '`@rcv isLocalSelector: `@arg' -> '`@rcv includesLocalSelector: `@arg'.
	^ self includesLocalSelector: aSelector
]
