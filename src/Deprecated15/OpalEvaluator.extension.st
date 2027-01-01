Extension { #name : 'OpalEvaluator' }

{ #category : '*Deprecated15' }
OpalEvaluator >> failBlock: aBlock [

	self deprecated: 'Use #onCompilationError: instead. Its block receives an OCCompilationError, and not a notice' in: #Pharo15.
	^ self onCompilationError: [ :error | aBlock cull: error errorNotices first ]
]
