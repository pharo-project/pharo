"
I test the reading of fluid definitions from their text.
"
Class {
	#name : 'FluidDefinitionTest',
	#superclass : 'TestCase',
	#category : 'CodeImport-Tests',
	#package : 'CodeImport-Tests'
}

{ #category : 'helpers' }
FluidDefinitionTest >> read: aString [

	^ FluidDefinition readFrom: aString ifNone: [ self fail: 'Not read: ' , aString ]
]

{ #category : 'tests' }
FluidDefinitionTest >> testClass [

	| definition |
	definition := self read: '(Object << #Foo
	layout: VariableLayout;
	traits: { TFoo + (TBar - {#bar}) };
	slots: { #x . #y };
	sharedVariables: { #Shared };
	sharedPools: { SomePool };
	tag: ''Base'';
	package: ''John''''s-Core'') install'.

	self assert: definition className equals: #Foo.
	self assert: definition superclassName equals: #Object.
	self assert: definition layoutName equals: #VariableLayout.
	self assert: definition traitCompositionString equals: 'TFoo + (TBar - {#bar})'.
	self assert: definition slotNames asArray equals: #( 'x' 'y' ).
	self assert: definition sharedVariableNames asArray equals: #( 'Shared' ).
	self assert: definition sharedPoolNames asArray equals: #( 'SomePool' ).
	self assert: definition tagName equals: #Base.
	self assert: definition packageName equals: #'John''s-Core'.
	self deny: definition isMeta.
	self deny: definition isTrait.
	self deny: definition hasComplexVariables
]

{ #category : 'tests' }
FluidDefinitionTest >> testClassSides [

	| definition |
	definition := self read: '(Object class << Foo class slots: { #x }) install'.
	self assert: definition className equals: #Foo.
	self assert: definition isMeta.
	self deny: definition isTrait.
	self assert: definition slotNames asArray equals: #( 'x' ).

	definition := self read: '(Trait << TFoo classTrait) install'.
	self assert: definition className equals: #TFoo.
	self assert: definition isMeta.
	self assert: definition isTrait
]

{ #category : 'tests' }
FluidDefinitionTest >> testComplexVariables [

	| definition |
	definition := self read: '(Object << #Foo slots: { #x . #y => ObservableSlot . (#z => SomeSlot default: 1; yourself) }; package: ''P'') install'.

	self assert: definition hasComplexVariables.
	self assert: definition slotNames asArray equals: #( 'x' 'y' 'z' ).
	self assert: definition slotDefinitions second equals: '#y => ObservableSlot'
]

{ #category : 'tests' }
FluidDefinitionTest >> testMissingParts [

	| definition |
	definition := self read: '(Object << #Foo) install'.

	self assert: definition className equals: #Foo.
	self assert: definition packageName isNil.
	self assert: definition tagName isNil.
	self assert: definition layoutName equals: #FixedLayout.
	self assertEmpty: definition slotNames.
	self assert: definition traitCompositionString equals: '{}'
]

{ #category : 'tests' }
FluidDefinitionTest >> testNilSuperclass [

	self assert: (self read: '(nil << #Foo package: ''P'') install') superclassName isNil
]

{ #category : 'tests' }
FluidDefinitionTest >> testOtherCode [

	#( 'Foo initialize' 'Object << #Foo' '(stream << name) install' '(stream << name size) install'
	   'Object subclass: #Foo instanceVariableNames: '''' classVariableNames: '''' package: ''P''' '(Object << ' ) do: [ :code |
		self assert: (FluidDefinition readFrom: code ifNone: [ nil ]) isNil ]
]

{ #category : 'tests' }
FluidDefinitionTest >> testTagAfterPackage [

	| definition |
	definition := self read: '(Object << #Foo package: ''P''; tag: ''Base'') install'.

	self assert: definition packageName equals: #P.
	self assert: definition tagName equals: #Base
]
