"
I test the modifications that `ShiftClassInstaller` makes in place in a class that uses traits: the methods of the traits stay methods of the traits. I am in Traits-Tests because the class installer does not know Traits. See `ShInPlaceModificationTest`.

## Variables

### Instance variables

- **trait** (`Trait`): a trait whose methods, on both sides, read the global `ShGlobalHiddenByAPool`.
- **pool** (`Class`): a subclass of `SharedPool` with a variable of the same name, which hides the global in the classes that use the pool.
"
Class {
	#name : 'ShInPlaceModificationTraitsTest',
	#superclass : 'TraitAbstractTest',
	#instVars : [
		'trait',
		'pool'
	],
	#category : 'Traits-Tests-ShiftClassInstaller',
	#package : 'Traits-Tests',
	#tag : 'ShiftClassInstaller'
}

{ #category : 'helpers' }
ShInPlaceModificationTraitsTest >> assertMethodsOfTheTraitIn: aClass [

	{
		aClass.
		aClass class } do: [ :behavior |
			self assert: (behavior >> #hidden) isFromTrait.
			self assert: (behavior >> #hidden) origin instanceSide identicalTo: trait.
			self deny: (behavior localSelectors includes: #hidden) ]
]

{ #category : 'running' }
ShInPlaceModificationTraitsTest >> setUp [

	super setUp.
	self class environment at: #ShGlobalHiddenByAPool put: #global.
	pool := self class classInstaller make: [ :builder |
		        builder
			        superclass: SharedPool;
			        name: #ShPoolHidingAGlobal;
			        sharedVariables: #( ShGlobalHiddenByAPool );
			        package: self packageNameForTests ].
	pool writeClassVariableNamed: #ShGlobalHiddenByAPool value: #poolVariable.
	trait := self newTrait: #TShInPlaceTrait.
	{
		trait.
		trait class } do: [ :behavior | behavior compile: 'hidden
	^ ShGlobalHiddenByAPool' classified: 'accessing' ]
]

{ #category : 'running' }
ShInPlaceModificationTraitsTest >> tearDown [
	"The classes that use the pool are removed before it: removing their trait rebuilds them, with their pools"

	#( ShInPlaceTraitedClass ShTraitedClassBuiltWithThePool ) do: [ :name | self class environment at: name ifPresent: [ :class | class removeFromSystem ] ].
	self class environment removeKey: #ShGlobalHiddenByAPool.
	super tearDown
]

{ #category : 'tests' }
ShInPlaceModificationTraitsTest >> testAddSharedPoolGivesTheMethodsOfAClassBuiltWithThePool [
	"The trait composition copies some methods, bound to the variables that the trait sees, and compiles the others in the class: the renamed methods, all of them when the trait has slots"

	{
		trait.
		(trait @ { #renamed -> #hidden }).
		(self newTrait: #TShInPlaceTraitWithSlots with: #( traitSlot ) traits: trait) } do: [ :composition |
			| modified built |
			modified := self newClass: #ShInPlaceTraitedClass traits: composition.
			modified addSharedPool: pool.
			built := self class classInstaller make: [ :builder |
				         builder
					         name: #ShTraitedClassBuiltWithThePool;
					         sharedPools: { pool };
					         traitComposition: composition;
					         package: self packageNameForTests ].
			#( hidden renamed ) do: [ :selector |
				self assert: (modified includesSelector: selector) equals: (built includesSelector: selector).
				(built includesSelector: selector) ifTrue: [ self assert: (modified new perform: selector) equals: (built new perform: selector) ] ].
			self assert: (modified perform: #hidden) equals: (built perform: #hidden) ]
]

{ #category : 'tests' }
ShInPlaceModificationTraitsTest >> testAddSharedPoolKeepsTheMethodsOfATrait [

	| class |
	class := self newClass: #ShInPlaceTraitedClass traits: trait.
	class addSharedPool: pool.
	self assertMethodsOfTheTraitIn: class.
	{
		trait.
		trait class } do: [ :behavior | behavior compile: 'hidden
	^ #changed' classified: 'accessing' ].
	self assert: (class new perform: #hidden) equals: #changed.
	self assert: (class perform: #hidden) equals: #changed.
	trait removeSelector: #hidden.
	self deny: (class includesSelector: #hidden)
]

{ #category : 'tests' }
ShInPlaceModificationTraitsTest >> testAddSharedPoolRecompilesTheMethodsOfAClassWithTraits [

	| class |
	class := self newClass: #ShInPlaceTraitedClass traits: trait.
	class compile: 'localHidden
	^ ShGlobalHiddenByAPool' classified: 'accessing'.
	class addSharedPool: pool.
	self assert: (class new perform: #localHidden) equals: #poolVariable.
	self assert: (class localSelectors includes: #localHidden).
	self assertMethodsOfTheTraitIn: class
]

{ #category : 'tests' }
ShInPlaceModificationTraitsTest >> testAddSharedPoolToATraitReachesItsUsers [

	| class |
	class := self newClass: #ShInPlaceTraitedClass traits: trait.
	trait addSharedPool: pool.
	self assert: (trait localSelectors includes: #hidden).
	self assert: (class new perform: #hidden) equals: #poolVariable.
	self assertMethodsOfTheTraitIn: class
]
