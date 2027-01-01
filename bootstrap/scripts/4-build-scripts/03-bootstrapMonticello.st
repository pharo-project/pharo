!ShMethodRecompiler methodsFor: 'private'!
recompileMethodsOf: anOldBehavior into: aNewBehavior
	"The methods of the bootstrapped image have no source to be compiled again from: copy them. Loading Shift-ClassBuilder at the end of the bootstrap of Monticello restores this method"

	| policy |
	policy := ShMethodRecompilationPolicy from: anOldBehavior to: aNewBehavior.
	anOldBehavior localSelectors do: [ :selector |
		| method |
		method := anOldBehavior compiledMethodAt: selector.
		(method hasSourceCode not or: [ (policy reasonToRecompile: method) isNil ])
			ifTrue: [ self copy: method into: aNewBehavior ]
			ifFalse: [ aNewBehavior compile: selector from: anOldBehavior ] ]! !


MonticelloBootstrap new bootstrap.
MCCacheRepository reset.

MCMethodDefinition initializersEnabled: true.
