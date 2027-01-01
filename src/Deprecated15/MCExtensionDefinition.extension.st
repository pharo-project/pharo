Extension { #name : 'MCExtensionDefinition' }

{ #category : '*Deprecated15' }
MCExtensionDefinition >> extendedClass [

	self
		deprecated: 'Use #extendedClassName instead.'
		in: #Pharo15
		transformWith: '`@rcv extendedClass' -> '`@rcv extendedClassName'.
	^ self extendedClassName
]

{ #category : '*Deprecated15' }
MCExtensionDefinition >> extendedClass: aString [

	self
		deprecated: 'Use #extendedClassName: instead.'
		in: #Pharo15
		transformWith: '`@rcv extendedClass: `@arg' -> '`@rcv extendedClassName: `@arg'.
	self extendedClassName: aString
]
