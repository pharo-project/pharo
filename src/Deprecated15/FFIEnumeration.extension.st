Extension { #name : 'FFIEnumeration' }

{ #category : '*Deprecated15' }
FFIEnumeration class >> defineEnumHierarchyAccesorFor: enumName [

	self
		deprecated: 'Use #defineEnumHierarchyAccessorFor: instead.'
		in: #Pharo15
		transformWith: '`@rcv defineEnumHierarchyAccesorFor: `@arg' -> '`@rcv defineEnumHierarchyAccessorFor: `@arg'.
	^ self defineEnumHierarchyAccessorFor: enumName
]
