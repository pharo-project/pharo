Extension { #name : 'ShiftClassBuilder' }

{ #category : '*Traits' }
ShiftClassBuilder >> beTrait [

	self
		superclass: nil;
		metaSuperclass: Trait
]

{ #category : '*Traits' }
ShiftClassBuilder >> classTraitComposition [

	^ self definition classTraitComposition
]

{ #category : '*Traits' }
ShiftClassBuilder >> classTraitComposition: aValue [
	"The enhander needs to be put to nil in case the trait composition is updated."

	builderEnhancer := nil.
	^ self definition classTraitComposition: aValue
]

{ #category : '*Traits' }
ShiftClassBuilder >> classTraits: aValue [
	"Added during the merge of FluidClassBuilder and ShiftClassBuilder"

	^ self classTraitComposition: aValue
]

{ #category : '*Traits' }
ShiftClassBuilder >> isTrait [
	^ self metaSuperclass == Trait or: [ self metaSuperclass inheritsFrom: Trait ]
]

{ #category : '*Traits' }
ShiftClassBuilder >> privateTraitComposition: aValue [
	"The enhander needs to be put to nil in case the trait composition is updated."

	builderEnhancer := nil.
	^ self definition traitComposition: aValue
]

{ #category : '*Traits' }
ShiftClassBuilder >> traitComposition [

	^ self definition traitComposition
]

{ #category : '*Traits' }
ShiftClassBuilder >> traitComposition: aValue [

	self classTraitComposition: aValue asTraitComposition classComposition.

	^ self privateTraitComposition: aValue
]

{ #category : '*Traits' }
ShiftClassBuilder >> traits: aValue [
	"Added during the merge of FluidClassBuilder and ShiftClassBuilder"

	^ self traitComposition: aValue
]
