Extension { #name : 'OpalEvaluator' }

{ #category : '*Deprecated15' }
OpalEvaluator >> failBlock: aBlock [

	self
		deprecated: 'Use #onCompilationError: instead.'
		in: #Pharo15
		transformWith: '`@rcv failBlock: `@arg' -> '`@rcv onCompilationError: `@arg'.
	^ self onCompilationError: aBlock
]
