Extension { #name : 'NonInteractiveTranscript' }

{ #category : '*Deprecated15-Kernel' }
NonInteractiveTranscript >> cr [

	self deprecated: 'Use #newLine instead.' in: #Pharo15 transformWith: '`@rcv cr' -> '`@rcv newLine'.

	self newLine
]

{ #category : '*Deprecated15-Kernel' }
NonInteractiveTranscript >> crShow: anObject [

	self deprecated: 'Use #newLineShow: instead.' in: #Pharo15 transformWith: '`@rcv crShow: `@arg' -> '`@rcv newLineShow: `@arg'.

	self newLineShow: anObject
]
