"
I check ReLintRunner on this package, with its rule ReLintRunnerTestRule and its fixture ReLintRunnerFixture.
"
Class {
	#name : 'ReLintRunnerTest',
	#superclass : 'TestCase',
	#category : 'Renraku-CLI-Tests',
	#package : 'Renraku-CLI-Tests'
}

{ #category : 'tests' }
ReLintRunnerTest >> critiques [

	^ (ReLintRunner packages: { self package } rules: { ReLintRunnerTestRule }) critiques
]

{ #category : 'tests' }
ReLintRunnerTest >> package [

	^ self class package
]

{ #category : 'tests' }
ReLintRunnerTest >> testCritiquesNameTheMethodsBreakingTheRule [

	self assert: (self critiques collect: [ :each | each sourceAnchor entity methodNode compiledMethod name ] as: Set) equals: {
			(ReLintRunnerFixture >> #violation) name.
			(Object >> #lintRunnerFixtureExtension) name } asSet
]

{ #category : 'tests' }
ReLintRunnerTest >> testNoRulesNoCritiques [

	self assertEmpty: (ReLintRunner packages: { self package } rules: #(  )) critiques
]

{ #category : 'tests' }
ReLintRunnerTest >> testRulesDefinedInAPackage [

	self assert: (ReLintRunner rulesDefinedIn: { self package }) asArray equals: { ReLintRunnerTestRule }
]
