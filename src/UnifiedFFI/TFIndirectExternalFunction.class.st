"
I am an external function whose address is stored in a global function pointer.
I reload that pointer on each validation so indirect callouts follow changes to the pointer variable.
"
Class {
	#name : 'TFIndirectExternalFunction',
	#superclass : 'TFExternalFunction',
	#category : 'UnifiedFFI-Base',
	#package : 'UnifiedFFI',
	#tag : 'Base'
}

{ #category : 'operations' }
TFIndirectExternalFunction >> validate [
	definition validate.
	handle := (ExternalAddress
		loadSymbol: functionName
		module: moduleName)
		pointerAt: 1
]
