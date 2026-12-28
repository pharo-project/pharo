Extension { #name : 'ShClassDefinition' }

{ #category : '*Traits' }
ShClassDefinition >> classTraitComposition [
	"The trait composition of the class side, data that the Traits package adds to the definition"

	^ self extensionAt: #classTraitComposition ifAbsent: [ TaEmptyComposition new ]
]

{ #category : '*Traits' }
ShClassDefinition >> classTraitComposition: aTraitOrComposition [
	"An empty composition is not stored: a definition without traits has no extension data"

	| composition |
	composition := aTraitOrComposition asTraitComposition.
	composition isEmpty ifTrue: [ self removeExtensionAt: #classTraitComposition ] ifFalse: [ self extensionAt: #classTraitComposition put: composition ]
]

{ #category : '*Traits' }
ShClassDefinition >> traitComposition [
	"The trait composition of the instance side, data that the Traits package adds to the definition"

	^ self extensionAt: #traitComposition ifAbsent: [ TaEmptyComposition new ]
]

{ #category : '*Traits' }
ShClassDefinition >> traitComposition: aTraitOrComposition [
	"An empty composition is not stored: a definition without traits has no extension data"

	| composition |
	composition := aTraitOrComposition asTraitComposition.
	composition isEmpty ifTrue: [ self removeExtensionAt: #traitComposition ] ifFalse: [ self extensionAt: #traitComposition put: composition ]
]
