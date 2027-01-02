Extension { #name : 'OCDoItSemanticScope' }

{ #category : '*Deprecated15' }
OCDoItSemanticScope >> evaluateDoIt: doItMethod [

	self deprecated: 'A scope does not execute code. Use OpalEvaluator' in: #Pharo15.
	^ self receiver withArgs: #(  ) executeMethod: doItMethod
]
