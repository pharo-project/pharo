Extension { #name : 'RGMethodDefinitionTest' }

{ #category : '*Manifest-Tests' }
RGMethodDefinitionTest >> testArrayStringForManifest [
	| method |
	method := thisContext method.

 	self
		assert: method asRingDefinition arrayStringForManifest
		equals: { #RGMethodDefinition . { self class name asSymbol . method selector . #false } }
]

{ #category : '*Manifest-Tests' }
RGMethodDefinitionTest >> testManifestReadOn [
	| method |
	method := thisContext method.

 	self
		assert: (RGMethodDefinition manifestReadOn: {
			self class name asSymbol .
			method selector .
			#false })
		equals: method asRingDefinition
]
