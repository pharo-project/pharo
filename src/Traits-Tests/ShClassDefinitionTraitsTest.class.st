"
I test the data that Traits adds to a `ShClassDefinition`: two definitions compare their trait compositions. I am in Traits-Tests because the class builder does not know Traits.
"
Class {
	#name : 'ShClassDefinitionTraitsTest',
	#superclass : 'TraitAbstractTest',
	#category : 'Traits-Tests-ShiftClassInstaller',
	#package : 'Traits-Tests',
	#tag : 'ShiftClassInstaller'
}

{ #category : 'tests' }
ShClassDefinitionTraitsTest >> testDefinitionOfAClassWithoutTraitsHasNoTraitData [

	| class definition |
	class := self newClass: #ShDefinitionClassWithoutTraits with: #( a ) traits: {  }.
	definition := ShClassDefinition fromClass: class.
	self assertEmpty: definition traitComposition.
	self assertEmpty: definition classTraitComposition.
	self assert: definition equals: (definition copy
		 traitComposition: {  };
		 classTraitComposition: {  };
		 yourself)
]

{ #category : 'tests' }
ShClassDefinitionTraitsTest >> testTraitCompositionsAreCompared [

	| trait class definition |
	trait := self newTrait: #TShDefinitionTrait with: #(  ).
	class := self newClass: #ShDefinitionTraitedClass with: #(  ) traits: trait.
	definition := ShClassDefinition fromClass: class.
	self assert: definition equals: (ShClassDefinition fromClass: class).
	self assert: definition hash equals: (ShClassDefinition fromClass: class) hash.
	self deny: definition equals: (definition copy
		 traitComposition: {  };
		 yourself).
	self deny: definition equals: (definition copy
		 traitComposition: trait - { #foo };
		 yourself)
]
