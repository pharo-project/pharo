"
I test `ShiftClassBuilder` as a facade over its `ShClassDefinition`: it copies the definition it is given, and selects one builder enhancer. `ShiftClassBuilderTest` tests its fluid messages.

## Variables

### Instance variables

- **classFactory** (`ClassFactoryForTestCase`): creates the classes of a test and removes them in `tearDown`.
"
Class {
	#name : 'ShiftClassBuilderDefinitionTest',
	#superclass : 'TestCase',
	#instVars : [
		'classFactory'
	],
	#category : 'Shift-ClassBuilder-Tests-Base',
	#package : 'Shift-ClassBuilder-Tests',
	#tag : 'Base'
}

{ #category : 'running' }
ShiftClassBuilderDefinitionTest >> setUp [

	super setUp.
	classFactory := ClassFactoryForTestCase environment: self class environment
]

{ #category : 'running' }
ShiftClassBuilderDefinitionTest >> tearDown [

	classFactory cleanUp.
	super tearDown
]

{ #category : 'tests' }
ShiftClassBuilderDefinitionTest >> testBuilderCopiesTheDefinitionItIsGiven [

	| definition class |
	definition := ShClassDefinition new
		              name: classFactory newBehaviorName;
		              slots: #( a );
		              package: classFactory packageName;
		              yourself.
	class := classFactory make: [ :builder |
		         builder
			         definition: definition;
			         slots: #( a b ) ].
	self assert: (class slots collect: [ :slot | slot name ]) equals: #( a b ).
	self assert: (definition slots collect: [ :slot | slot name ]) equals: #( a )
]

{ #category : 'tests' }
ShiftClassBuilderDefinitionTest >> testBuilderWithoutDefinitionGetsAnEmptyOne [
	"A builder created before builders had a definition has none after the update"

	| builder |
	builder := ShiftClassBuilder basicNew.
	self assert: builder name isNil.
	builder name: #ShBuilderWithoutDefinition.
	self assert: builder definition name equals: #ShBuilderWithoutDefinition
]

{ #category : 'tests' }
ShiftClassBuilderDefinitionTest >> testExtensionDataAreNotLookedUpByName [
	"The data that a package adds to a definition have accessors: the builder does not answer unknown messages from them"

	self deny: (ShiftClassBuilder includesSelector: #doesNotUnderstand:).
	self should: [ ShiftClassBuilder new perform: #extensionThatDoesNotExist ] raise: MessageNotUnderstood
]

{ #category : 'tests - enhancers' }
ShiftClassBuilderDefinitionTest >> testSeveralApplicableEnhancersAreAnError [
	"Both an extension and a class built by the enhancer mock: no enhancer knows how to build what the other adds"

	self
		should: [ (Extension << #ShClassBuiltByTheEnhancerMock) builderEnhancer ]
		raise: Error
		whoseDescriptionIncludes: 'Several builder enhancers apply'
		description: 'Two applicable enhancers must be an error'
]

{ #category : 'tests - enhancers' }
ShiftClassBuilderDefinitionTest >> testTheMostSpecificApplicableEnhancerIsSelected [
	"ShSpecializedEnhancerMock inherits when ShEnhancerMock applies: it specializes it"

	self assert: (Object << #ShClassBuiltByTheEnhancerMock) builderEnhancer class identicalTo: ShSpecializedEnhancerMock
]
