"
Unit and security regression tests for non-evaluating trait composition parsing in RGBehaviorDefinition and RGSafeTraitCompositionParser.
"
Class {
	#name : 'RGSafeTraitCompositionParserTest',
	#superclass : 'TestCase',
	#category : 'Ring-Definitions-Core-Tests-Base',
	#package : 'Ring-Definitions-Core-Tests',
	#tag : 'Base'
}

{ #category : 'tests' }
RGSafeTraitCompositionParserTest >> testParsesEmptySingleSequenceClassTraitAliasExclusionAndPrecedence [

	| def composition |
	def := RGClassDefinition named: #SampleRingClass.
	self assert: def traitComposition isEmpty.

	def traitCompositionSource: 'TComparable'.
	self assert: def traitComposition traits equals: { TComparable }.

	def traitCompositionSource: 'TComparable classTrait'.
	self assert: def traitComposition traits equals: { TComparable classTrait }.

	def traitCompositionSource: '(TComparable @ {#myBetween:and: -> #between:and:}) - {#min:} + TAssertable'.
	composition := def traitComposition.
	self assert: composition traits size equals: 2.
	self assert: (composition allSelectors includes: #myBetween:and:).
	self deny: (composition allSelectors includes: #min:).

	def traitCompositionSource: '(TComparable + TAssertable) withPrecedenceOf: TAssertable'.
	self assert: def traitComposition class equals: TaPrecedenceComposition.

	def traitCompositionSource: '{TComparable} + TAssertable'.
	self assert: def traitComposition traits asArray equals: { TComparable . TAssertable }
]

{ #category : 'tests' }
RGSafeTraitCompositionParserTest >> testRejectsArbitraryCodeExecutionWithoutSideEffects [

	| executed probeEnv def |
	executed := false.
	probeEnv := IdentityDictionary new.
	probeEnv at: #TComparable put: TComparable.
	probeEnv at: #Object put: Object.
	probeEnv at: #SideEffectTarget put: [ executed := true ].

	def := RGClassDefinition named: #UntrustedRingClass.
	def environment: probeEnv.

	#(
		'SideEffectTarget value'
		'[ SideEffectTarget value ] value'
		'TComparable + (SideEffectTarget value)'
		'Object'
		'Object + TComparable'
		'Object new'
		'1 + 2'
		'TComparable perform: #inspect'
		'TComparable +'
	) do: [ :maliciousSource |
		def traitCompositionSource: maliciousSource.
		self should: [ def traitComposition ] raise: Error.
		self deny: executed ]
]
