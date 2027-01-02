Extension { #name : 'OCProgramNode' }

{ #category : '*DebugPoints-Tools' }
OCProgramNode >> hasDebugPointOfType: aDebugPointSubClass [
	
	^self links anySatisfy: [ :link | link metaObject isKindOf: aDebugPointSubClass ]
]
