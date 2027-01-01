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

{ #category : 'tests' }
ShClassDefinitionTraitsTest >> testTraitsAreReplacedInTheOperationsOfAComposition [
	"A class modification replaces the traits that it rebuilds"

	| trait otherTrait newTrait |
	trait := self newTrait: #TShDefinitionTrait with: #( a ).
	otherTrait := self newTrait: #TShOtherDefinitionTrait with: #(  ).
	newTrait := self newTrait: #TShNewDefinitionTrait with: #( a ).

	{
		[ :each | each asTraitComposition ].
		[ :each | each - { #foo } ].
		[ :each | each @ { (#bar -> #foo) } ].
		[ :each | each -- #a ].
		[ :each | otherTrait + each ].
		[ :each | otherTrait + each withPrecedenceOf: each ] } do: [ :compositionWith |
			| definition |
			definition := ShClassDefinition new
				              traitComposition: (compositionWith value: trait);
				              classTraitComposition: (compositionWith value: trait) classComposition;
				              yourself.

			definition replaceClasses: {
				(trait -> newTrait).
				(trait class -> newTrait class) } asDictionary.

			self assert: definition traitComposition equals: (compositionWith value: newTrait) asTraitComposition.
			self assert: definition classTraitComposition equals: (compositionWith value: newTrait) classComposition ]
]
