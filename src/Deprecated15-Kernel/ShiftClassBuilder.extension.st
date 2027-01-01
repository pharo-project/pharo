Extension { #name : 'ShiftClassBuilder' }

{ #category : '*Deprecated15-Kernel' }
ShiftClassBuilder >> addChangeComparer: aComparerClass [
	"Nothing to do: a class modification compares the old and the new classes once, in ShClassChange"

	self
		deprecated: 'A class modification compares the classes itself: change comparers are not used anymore. A builder enhancer can rebuild other classes with #classesReferringTo:'
		in: #Pharo15
		transformWith: '`@receiver addChangeComparer: `@argument' -> '`@receiver'
]

{ #category : '*Deprecated15-Kernel' }
ShiftClassBuilder >> builderEnhancer: anObject [
	"The enhancer is selected again when the class is built: the one set here is replaced"

	self deprecated: 'The enhancer is selected by the class-side #isApplicableFor: of the enhancers' in: #Pharo15.
	builderEnhancer := anObject.

	builderEnhancer initializeBuilder: self
]

{ #category : '*Deprecated15-Kernel' }
ShiftClassBuilder >> layoutDefinition [
	"I answer the definition of the class, which holds the layout with the rest. Its API differs from the old layout definition"

	self deprecated: 'The layout is part of the class definition: use the accessors of the builder, such as #slots, #classSlots, #sharedVariables, #sharedPools and #layoutClass' in: #Pharo15.
	^ self definition
]

{ #category : '*Deprecated15-Kernel' }
ShiftClassBuilder >> propertyAt: aKey [

	self deprecated: 'The data that a package adds to a class definition have accessors in this package, such as #traitComposition or #extendedClass' in: #Pharo15.
	^ self definition extensionAt: aKey ifAbsent: [ KeyNotFound signalFor: aKey ]
]

{ #category : '*Deprecated15-Kernel' }
ShiftClassBuilder >> propertyAt: aKey put: aValue [

	self
		deprecated: 'The data that a package adds to a class definition have accessors in this package, such as #traitComposition: or #extendedClass:'
		in: #Pharo15
		transformWith: '`@receiver propertyAt: `@key put: `@value' -> '`@receiver definition extensionAt: `@key put: `@value'.
	self definition extensionAt: aKey put: aValue
]
