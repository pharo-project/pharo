Extension { #name : 'CompiledMethod' }

{ #category : '*System-Interpreter' }
CompiledMethod >> markerOrNil [
	^ self encoderClass markerOrNilFor: self
]
