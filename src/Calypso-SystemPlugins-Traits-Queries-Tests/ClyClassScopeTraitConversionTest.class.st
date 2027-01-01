"
I test that converting a class scope takes traits into account, for each kind of class scope.
"
Class {
	#name : 'ClyClassScopeTraitConversionTest',
	#superclass : 'ClyAbstractNavigationEnvironmentTest',
	#category : 'Calypso-SystemPlugins-Traits-Queries-Tests',
	#package : 'Calypso-SystemPlugins-Traits-Queries-Tests'
}

{ #category : 'running' }
ClyClassScopeTraitConversionTest >> sampleScopes [

	^ { ClyClassScope. ClyInstanceSideScope. ClyClassSideScope. ClyBothMetaLevelClassScope } collect: [ :each |
		  each ofAll: { ClyClassWithTraits. ClySubclassWithTraitsOfClassWithTraits } in: environment ]
]

{ #category : 'tests' }
ClyClassScopeTraitConversionTest >> testConvertingToInheritedScopeShouldAddInheritedTraits [

	self sampleScopes do: [ :each | self assert: (each asInheritedScope representsScope: ClyInheritedTraitScope) ]
]

{ #category : 'tests' }
ClyClassScopeTraitConversionTest >> testConvertingToInheritingScopeShouldAddTraitUsers [

	self sampleScopes do: [ :each | self assert: (each asInheritingScope representsScope: ClyTraitUserScope) ]
]
