Extension { #name : 'Object' }

{ #category : '*Deprecated15-Kernel' }
Object >> crTrace [

	self deprecated: 'Use #newLineTrace instead.' in: #Pharo15 transformWith: '`@rcv crTrace' -> '`@rcv newLineTrace'.

	self newLineTrace
]

{ #category : '*Deprecated15-Kernel' }
Object >> crTrace: aString [

	self
		deprecated: 'Use #newLineTrace: instead'
		in: #Pharo15
		transformWith: '`@rcv crTrace: `@arg' -> '`@rcv newLineTrace: `@arg'.

	self newLineTrace: aString
]

{ #category : '*Deprecated15-Kernel' }
Object >> traceCr [

	self deprecated: 'Use #traceNewLine instead.' in: #Pharo15 transformWith: '`@rcv traceCr' -> '`@rcv traceNewLine'.

	self traceNewLine
]

{ #category : '*Deprecated15-Kernel' }
Object >> traceCr: anObject [

	self deprecated: 'Use #traceNewLine: instead.' in: #Pharo15 transformWith: '`@rcv traceCr: `@arg' -> '`@rcv traceNewLine: `@arg'.

	self traceNewLine: anObject
]

{ #category : '*Deprecated15-Kernel' }
Object >> traceCrTab: anObject [

	self
		deprecated: 'Use #traceNewLineTab: instead.'
		in: #Pharo15
		transformWith: '`@rcv traceCrTab: `@arg' -> '`@rcv traceNewLineTab: `@arg'.

	self traceNewLineTab: anObject
]
